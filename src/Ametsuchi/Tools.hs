-- | Read and compare compiled worlds. Every response names the base revision.
module Ametsuchi.Tools (dispatch, preview, deltaJson) where

import Ametsuchi.Codec
  ( boundsJson, editJson, nodeJson, parseEdit, parseVec, partJson, poseJson
  , touchJson, vecJson, worldJson
  )
import Ametsuchi.Compile (Build, Delta (..))
import qualified Ametsuchi.Compile as Compile
import qualified Ametsuchi.Geometry as Geometry
import Ametsuchi.Json (J (..))
import qualified Ametsuchi.Spatial as Spatial
import Ametsuchi.Types
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.List (find, intercalate, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set

type Fields = [(String, J)]

detailLimit :: Int
detailLimit = 100

-- | Run one tool with the same arguments on the CLI or over MCP.
dispatch :: Build -> String -> J -> Either String J
dispatch build name json = case name of
  "inspect" -> do
    arguments <- checkedOptions ["id"] json
    selected <- optional arguments "id" asString
    case selected of
      Nothing -> Right (result build (worldSummary build))
      Just key -> result build <$> inspectKey build key
  "query" -> do
    arguments <- checkedOptions ["lower", "upper", "tag", "limit", "offset"] json
    low <- required arguments "lower" parseVec
    high <- required arguments "upper" parseVec
    box <- orderedBounds low high
    tag <- optional arguments "tag" asString
    limit <- optional arguments "limit" asLimit
    skip <- optional arguments "offset" asOffset
    Right (result build (query build box tag (maybe 100 id limit) (maybe 0 id skip)))
  "probe" -> do
    arguments <- checkedOptions ["at"] json
    point <- required arguments "at" parseVec
    Right (probe build point)
  "sight" -> do
    arguments <- checkedOptions ["from", "to"] json
    start <- required arguments "from" parseVec
    end <- required arguments "to" parseVec
    Right (result build (sight build start end))
  "preview_edits" -> do
    arguments <- checkedOptions ["edits"] json
    edits <- required arguments "edits" asEdits
    preview build edits
  "compare" -> do
    arguments <- checkedOptions ["edits", "at"] json
    edits <- required arguments "edits" asEdits
    point <- optional arguments "at" parseVec
    next <- applyProposal build edits
    let probes = maybe [] (\atPoint -> [("before", probe build atPoint), ("after", probe next atPoint)]) point
    Right (result build (proposalFields build next edits ++ probes))
  _ -> Left ("Unknown tool " ++ show name)

result :: Build -> Fields -> J
result build fields = Obj (("revision", Str (Compile.revision build)) : fields)

worldSummary :: Build -> Fields
worldSummary build =
  [ ("seed", intJson (seed world))
  , ("bounds", maybe Null boundsJson (Spatial.indexBounds (Compile.index build)))
  , ("nodeCount", intJson nodeCount)
  , ("partCount", intJson (length (Compile.parts build)))
  , ("touchCount", intJson (length (touches world)))
  , ("nodes", Arr (map nodeJson (take detailLimit (nodes world))))
  , ("truncated", Boolean (nodeCount > detailLimit))
  ]
  where
    world = Compile.source build
    nodeCount = length (nodes world)

inspectKey :: Build -> Key -> Either String Fields
inspectKey build key = do
  node <- maybe unknownKey Right (Map.lookup ownerKey sourceNodes)
  let selectedPart = Compile.part build key
      selectedTouch = find ((== key) . target) (touches world)
  unless (key == ownerKey || isJust selectedPart || isJust selectedTouch) unknownKey
  let sourcePose = Compile.absolute build ownerKey
      selectedPose = case selectedPart of
        Just item -> Just (pose item)
        Nothing | key == ownerKey -> sourcePose
        Nothing -> Nothing
      ownedParts = filter ((== ownerKey) . owner) (Compile.parts build)
      partCount = length ownedParts
  Right
    [ ("id", Str key)
    , ("owner", Str ownerKey)
    , ("node", nodeJson node)
    , ("nodePose", maybe Null poseJson sourcePose)
    , ("pose", maybe Null poseJson selectedPose)
    , ("ancestry", keysJson (ancestry key node sourceNodes))
    , ("part", maybe Null partJson selectedPart)
    , ("bounds", maybe Null (boundsJson . Geometry.bounds) selectedPart)
    , ("touch", maybe Null touchJson selectedTouch)
    , ("parts", keysJson (take detailLimit (map partId ownedParts)))
    , ("partCount", intJson partCount)
    , ("truncated", Boolean (partCount > detailLimit))
    ]
  where
    world = Compile.source build
    ownerKey = sourceKey key
    sourceNodes = Map.fromList [(nodeId n, n) | n <- nodes world]
    unknownKey = Left ("No node or part named " ++ show key)

sourceKey :: Key -> Key
sourceKey = takeWhile (/= '/')

ancestry :: Key -> Node -> Map.Map Key Node -> [Key]
ancestry key sourceNode sourceNodes = walk sourceNode [nodeId sourceNode | key /= nodeId sourceNode]
  where
    walk node path = case parent node of
      Nothing -> path
      Just attachment ->
        let parentKey = sourceKey attachment
            throughParent = [parentKey | parentKey /= attachment] ++ (attachment : path)
        in case Map.lookup parentKey sourceNodes of
          Nothing -> throughParent
          Just parentNode -> walk parentNode throughParent

query :: Build -> Bounds -> Maybe String -> Int -> Integer -> Fields
query build box tag limit skip =
  [ ("bounds", boundsJson box)
  , ("tag", maybe Null Str tag)
  , ("limit", intJson limit)
  , ("offset", Num (fromInteger skip))
  , ("total", intJson total)
  , ("nextOffset", if end < total then intJson end else Null)
  , ("parts", Arr (map partJson page))
  ]
  where
    accepts candidate = maybe True (\label -> elem label (labels candidate)) tag
    matches = sortOn partId (filter accepts (Spatial.query box (Compile.index build)))
    total = length matches
    start = fromInteger (min skip (toInteger total))
    page = take limit (drop start matches)
    end = start + length page

orderedBounds :: V3 -> V3 -> Either String Bounds
orderedBounds low@(V3 lx ly lz) high@(V3 hx hy hz)
  | lx <= hx && ly <= hy && lz <= hz = Right (Bounds low high)
  | otherwise = Left "The lower corner must be at or below the upper corner on each axis"

probe :: Build -> V3 -> J
probe build point@(V3 x y z) = result build
  [ ("at", vecJson point)
  , ("support", maybe Null surfaceJson support)
  , ("surfaces", Arr (map surfaceJson (take detailLimit surfaces)))
  , ("surfaceCount", intJson surfaceCount)
  , ("covering", keysJson (take detailLimit covering))
  , ("coveringCount", intJson coveringCount)
  , ("truncated", Boolean (surfaceCount > detailLimit || coveringCount > detailLimit))
  ]
  where
    tree = Compile.index build
    top candidate = (candidate,) <$> Geometry.topAt candidate x z
    surfaces = sortOn (\(candidate, height) -> (Down height, partId candidate)) $
      mapMaybe top (Spatial.queryXZ x z tree)
    support = find (\(candidate, height) -> purpose candidate == Solid && height <= y) surfaces
    covers candidate = purpose candidate == Solid && isJust (Geometry.segmentHit point point candidate)
    covering = map partId . sortOn partId . filter covers $ Spatial.query (Bounds point point) tree
    surfaceCount = length surfaces
    coveringCount = length covering

surfaceJson :: (Part, Double) -> J
surfaceJson (candidate, height) = Obj
  [ ("id", Str (partId candidate))
  , ("owner", Str (owner candidate))
  , ("use", Str role)
  , ("height", Num height)
  ]
  where
    role = case purpose candidate of
      Solid -> "solid"
      Scenic -> "scenic"
      Trigger -> "trigger"

sight :: Build -> V3 -> V3 -> Fields
sight build start end =
  [ ("from", vecJson start)
  , ("to", vecJson end)
  , ("visible", Boolean (not (isJust nearest)))
  , ("blocker", maybe Null blockerJson nearest)
  ]
  where
    nearest = Spatial.raycast start end intersect (Compile.index build)
    intersect _ candidate
      | purpose candidate == Trigger = Nothing
      | otherwise = (\fraction -> Spatial.Hit fraction candidate) <$> Geometry.segmentHit start end candidate
    blockerJson (Spatial.Hit fraction candidate) = Obj
      [ ("id", Str (partId candidate))
      , ("owner", Str (owner candidate))
      , ("fraction", Num fraction)
      , ("at", vecJson (plus (scale (1 - fraction) start) (scale fraction end)))
      ]

-- | Apply edits to a fresh build and return a proposal tied to the base revision.
preview :: Build -> [Edit] -> Either String J
preview build edits = do
  next <- applyProposal build edits
  Right (result build (proposalFields build next edits ++ [("world", worldJson (Compile.source next))]))

applyProposal :: Build -> [Edit] -> Either String Build
applyProposal build edits = first renderProblems (Compile.apply build edits)
  where
    renderProblems problems =
      let (shown, rest) = splitAt detailLimit problems
          suffix = [show (length rest) ++ " more errors" | not (null rest)]
      in intercalate "\n" (shown ++ suffix)

proposalFields :: Build -> Build -> [Edit] -> Fields
proposalFields base next edits =
  [ ("edits", Arr (map editJson edits))
  , ("newRevision", Str (Compile.revision next))
  , ("delta", deltaJson (Compile.difference base next))
  ]

-- | The first 100 IDs of each change kind, with full counts.
deltaJson :: Delta -> J
deltaJson (Delta new gone changed) = Obj
  ( [ (name, keysJson (take detailLimit keys)) | (name, keys) <- groups ]
    ++ [ ("counts", Obj [(name, intJson count) | (name, count) <- counts])
       , ("truncated", Boolean (any ((> detailLimit) . snd) counts))
       ]
  )
  where
    groups = [("added", new), ("removed", gone), ("modified", changed)]
    counts = [(name, length keys) | (name, keys) <- groups]

intJson :: Int -> J
intJson = Num . fromIntegral

keysJson :: [Key] -> J
keysJson = Arr . map Str

checkedOptions :: [String] -> J -> Either String Fields
checkedOptions allowed (Obj fields) = do
  check Set.empty fields
  Right fields
  where
    check _ [] = Right ()
    check seen ((key, _):rest) = do
      unless (elem key allowed) (Left ("Unknown tool argument " ++ show key))
      when (Set.member key seen) (Left ("Duplicate tool argument " ++ show key))
      check (Set.insert key seen) rest
checkedOptions _ _ = Left "Tool arguments must be an object"

required :: Fields -> String -> (J -> Either String a) -> Either String a
required fields key reader = case lookup key fields of
  Nothing -> Left ("Missing tool argument " ++ show key)
  Just value -> readArgument key reader value

optional :: Fields -> String -> (J -> Either String a) -> Either String (Maybe a)
optional fields key reader = traverse (readArgument key reader) (lookup key fields)

readArgument :: String -> (J -> Either String a) -> J -> Either String a
readArgument key reader = first (\reason -> "Invalid tool argument " ++ show key ++ ", " ++ reason) . reader

asString :: J -> Either String String
asString (Str value) = Right value
asString _ = Left "expected a string"

asLimit :: J -> Either String Int
asLimit (Num value)
  | 1 <= value && value <= 1000
  , (whole, 0) <- properFraction value = Right whole
asLimit _ = Left "expected an integer between 1 and 1000"

asOffset :: J -> Either String Integer
asOffset (Num value)
  | value >= 0 && not (isInfinite value)
  , (whole, 0) <- properFraction value = Right whole
asOffset _ = Left "expected a nonnegative integer"

asEdits :: J -> Either String [Edit]
asEdits (Arr values) = readEdits (0 :: Int) [] values
  where
    readEdits _ edits [] = Right (reverse edits)
    readEdits !index edits (value:rest) = do
      edit <- first (\reason -> "item " ++ show index ++ ", " ++ reason) (parseEdit value)
      readEdits (index + 1) (edit : edits) rest
asEdits _ = Left "expected an edit array"
