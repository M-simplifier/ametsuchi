module ToolsTests (tests) where

import Ametsuchi.Codec (editJson, parseWorld, poseJson, vecJson)
import qualified Ametsuchi.Compile as Compile
import Ametsuchi.Json (J (..))
import Ametsuchi.Tools (dispatch, preview)
import Ametsuchi.Types
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)

tests :: IO ()
tests = do
  inspection
  queryPages
  spatialReadings
  proposals
  boundedDetails
  malformedArguments

inspection :: IO ()
inspection = do
  let root = Node "root" Nothing (Pose (V3 10 0 0) 0) Group "#bbbbbb" Solid []
      cottage = Node "cottage" (Just "root") (Pose (V3 3 0 0) 0) (House (V3 6 3 5) 1) "#774455" Solid []
      marker = Node "marker" (Just "cottage/walls") (Pose (V3 0 3 0) 0) Group "#bbbbbb" Scenic []
      roof = Touch "cottage/roof" (V3 0 0 0) Nothing True
      walls = Touch "cottage/walls" (V3 0 0.5 0) (Just "#224466") False
  build <- right "compile hierarchy" (Compile.compile (World 3 [root, cottage, marker] [walls, roof]))
  summary <- call build "inspect" []
  equal "summary revision" (Just (Str (Compile.revision build))) (get "revision" summary)
  equal "summary node count" (Just (Num 3)) (get "nodeCount" summary)
  equal "summary touch count" (Just (Num 2)) (get "touchCount" summary)
  let inspect key = call build "inspect" [("id", Str key)]
  wallInfo <- inspect "cottage/walls"
  equal "generated part owner" (Just (Str "cottage")) (get "owner" wallInfo)
  equal "generated part parent chain" (Just (keys ["root", "cottage"])) (get "ancestry" wallInfo)
  equal "source node world placement" (Just (poseJson (Pose (V3 13 0 0) 0))) (get "nodePose" wallInfo)
  equal "visible retouched part placement" (Just (poseJson (Pose (V3 13 0.5 0) 0))) (get "pose" wallInfo)
  equal "visible retouched paint" (Just (Str "#224466")) (get "part" wallInfo >>= get "colour")
  attached <- inspect "marker"
  equal "ancestry includes a generated attachment"
    (Just (keys ["root", "cottage", "cottage/walls"])) (get "ancestry" attached)
  equal "child follows retouched attachment"
    (Just (poseJson (Pose (V3 13 3.5 0) 0))) (get "pose" attached)
  hiddenRoof <- inspect "cottage/roof"
  equal "hidden part can still be identified" (Just (Str "cottage")) (get "owner" hiddenRoof)
  equal "hidden part has no visible geometry" (Just Null) (get "part" hiddenRoof)
  equal "hidden part retains its edit" (Just (Boolean True)) (get "touch" hiddenRoof >>= get "hidden")
  rejects "unresolved generated ID is not its owner" "No node or part"
    (dispatch build "inspect" (Obj [("id", Str "cottage/does-not-exist")]))

queryPages :: IO ()
queryPages = do
  let atOrigin key nodeTags = (block key (V3 0 0 0) Solid) {tags = nodeTags}
      allNodes = [atOrigin "b" ["stone"], atOrigin "a" [], atOrigin "c" ["stone"], atOrigin "hidden" ["stone"]]
      touchesToApply = [Touch "hidden" (V3 0 0 0) Nothing True]
  build <- right "compile query sample" (Compile.compile (World 0 allNodes touchesToApply))
  let box = [("lower", vecJson (V3 (-1) 0 (-1))), ("upper", vecJson (V3 1 2 1))]
      stonePage = box ++ [("tag", Str "stone"), ("limit", Num 1)]
  firstPage <- call build "query" stonePage
  equal "query adds revision" (Just (Str (Compile.revision build))) (get "revision" firstPage)
  equal "tag filter and hidden part excluded from total" (Just (Num 2)) (get "total" firstPage)
  equal "results are sorted by part ID" [Str "b"] (partIds firstPage)
  equal "query has another page" (Just (Num 1)) (get "nextOffset" firstPage)
  secondPage <- call build "query" (stonePage ++ [("offset", Num 1)])
  equal "offset selects the next part" [Str "c"] (partIds secondPage)
  equal "final page has no continuation" (Just Null) (get "nextOffset" secondPage)
  beyondEnd <- call build "query" (stonePage ++ [("offset", Num 1e20)])
  equal "large offset yields an empty page" (Just (Arr [])) (get "parts" beyondEnd)

spatialReadings :: IO ()
spatialReadings = do
  let sphere = Node "ball" Nothing identity (Primitive (Ball 1)) "#dddddd" Solid []
      floorNode = block "floor" (V3 0 (-2) 0) Solid
  sphereBuild <- right "compile support sample" (Compile.compile (World 0 [sphere, floorNode] []))
  insideBox <- call sphereBuild "probe" [("at", vecJson (V3 0.9 0.2 0))]
  equal "solid support under the point" (Just (Str "floor")) (get "support" insideBox >>= get "id")
  equal "sphere AABB does not count as covering geometry" (Just (Arr [])) (get "covering" insideBox)
  insideBall <- call sphereBuild "probe" [("at", vecJson (V3 0 1 0))]
  equal "point in a sphere is covered" (Just (keys ["ball"])) (get "covering" insideBall)
  aboveBall <- call sphereBuild "probe" [("at", vecJson (V3 0 3 0))]
  equal "sphere top is the nearest solid surface below" (Just (Num 2)) (get "support" aboveBall >>= get "height")
  equal "queryXZ contains both surfaces" (Just (Num 2)) (get "surfaceCount" aboveBall)

  let cylinder = Node "round" Nothing identity (Primitive (Cylinder 1 1)) "#ffffff" Solid []
      near = block "near" (V3 0.9 2 0.9) Scenic
      far = block "far" (V3 0.9 4 0.9) Solid
      triggerVolume = block "zone" (V3 0.9 1 0.9) Trigger
      hiddenPart = block "hidden" (V3 0.9 1.5 0.9) Solid
      mask = Touch "hidden" (V3 0 0 0) Nothing True
  rayBuild <- right "compile obstruction sample" $
    Compile.compile (World 0 [far, hiddenPart, near, cylinder, triggerVolume] [mask])
  let alongRay toY = call rayBuild "sight"
        [("from", vecJson (V3 0.9 0 0.9)), ("to", vecJson (V3 0.9 toY 0.9))]
  obstruction <- alongRay 5
  equal "sight excludes hidden parts, triggers, and the cylinder box corner"
    (Just (Str "near")) (get "blocker" obstruction >>= get "id")
  equal "sight returns the first exact contact" (Just (Num 0.4)) (get "blocker" obstruction >>= get "fraction")
  equal "scenic part blocks sight" (Just (Boolean False)) (get "visible" obstruction)
  clearRay <- alongRay 0.9
  equal "a ray through an empty AABB corner remains clear" (Just (Boolean True)) (get "visible" clearRay)
  equal "a clear ray has no blocker" (Just Null) (get "blocker" clearRay)
  sceneryProbe <- call rayBuild "probe" [("at", vecJson (V3 0.9 2.5 0.9))]
  equal "scenery occupying the probe is not a covering solid" (Just (keys [])) (get "covering" sceneryProbe)

proposals :: IO ()
proposals = do
  base <- onePlatform
  let raise = Retouch (Touch "platform" (V3 0 0.5 0) Nothing False)
      editArray = Arr (map editJson [raise])
      samplePoint = vecJson (V3 0 1.25 0)
      arguments = [("edits", editArray)]
  draft <- right "typed preview" (preview base [raise])
  throughTool <- call base "preview_edits" arguments
  equal "the proposal tool uses the same preview" draft throughTool
  equal "proposal records the source revision" (Just (Str (Compile.revision base))) (get "revision" draft)
  equal "proposal carries executable edits" (Just editArray) (get "edits" draft)
  equal "moving only a part records a modification" (Just (keys ["platform"])) (get "delta" draft >>= get "modified")
  newWorldJson <- maybe (fail "preview must return its world") pure (get "world" draft)
  newWorld <- right "load preview world" (parseWorld newWorldJson)
  reconstructed <- right "compile preview world" (Compile.compile newWorld)
  equal "preview revision matches the proposed source" (Just (Str (Compile.revision reconstructed))) (get "newRevision" draft)
  comparison <- call base "compare" (arguments ++ [("at", samplePoint)])
  equal "comparison keeps the preview delta" (get "delta" draft) (get "delta" comparison)
  equal "point is initially above the platform" (Just (keys [])) (get "before" comparison >>= get "covering")
  equal "point lies inside the proposed platform"
    (Just (keys ["platform"])) (get "after" comparison >>= get "covering")
  equal "after-probe refers to the proposed revision" (get "newRevision" draft) (get "after" comparison >>= get "revision")
  unchanged <- call base "probe" [("at", samplePoint)]
  equal "proposal leaves the base world intact" (Just unchanged) (get "before" comparison)
  comparisonOnly <- call base "compare" arguments
  equal "no comparison probe when at is absent" Nothing (get "before" comparisonOnly)
  rejects "an edit against a missing node rejects the whole proposal" "no node"
    (preview base [raise, Remove "missing"])

boundedDetails :: IO ()
boundedDetails = do
  let keysForWorld = ["part" ++ show index | index <- [1 :: Int .. 105]]
      world = World 0 [block key (V3 0 0 0) Solid | key <- keysForWorld] []
  build <- right "compile a dense sample" (Compile.compile world)
  summary <- call build "inspect" []
  equal "summary contains the full count" (Just (Num 105)) (get "nodeCount" summary)
  equal "summary bounds node detail" 100 (arraySize (get "nodes" summary))
  equal "summary marks truncated detail" (Just (Boolean True)) (get "truncated" summary)
  reading <- call build "probe" [("at", vecJson (V3 0 0.25 0))]
  equal "probe contains the full covering count" (Just (Num 105)) (get "coveringCount" reading)
  equal "probe bounds covering detail" 100 (arraySize (get "covering" reading))
  equal "probe marks truncated detail" (Just (Boolean True)) (get "truncated" reading)
  proposal <- right "preview many modifications" (preview build [Move key (Pose (V3 1 0 0) 0) | key <- keysForWorld])
  let delta = get "delta" proposal
  equal "proposal contains the full modification count" (Just (Num 105)) (delta >>= get "counts" >>= get "modified")
  equal "proposal bounds modification detail" 100 (arraySize (delta >>= get "modified"))
  equal "proposal marks truncated detail" (Just (Boolean True)) (delta >>= get "truncated")

malformedArguments :: IO ()
malformedArguments = do
  base <- onePlatform
  let validBox = [("lower", vecJson (V3 0 0 0)), ("upper", vecJson (V3 1 1 1))]
      callBad name args = dispatch base name (Obj args)
  forM_
    [ ("unknown option", "Unknown tool argument", callBad "inspect" [("path", Str "world.json")])
    , ("duplicate option", "Duplicate tool argument", callBad "inspect" [("id", Str "platform"), ("id", Str "platform")])
    , ("wrong option type", "Invalid tool argument", callBad "inspect" [("id", Boolean False)])
    , ("unknown tool", "Unknown tool", callBad "explode" [])
    , ("not an object", "must be an object", dispatch base "inspect" (Arr []))
    , ("non-finite coordinate", "finite number", callBad "probe" [("at", Arr [Num 0, Num (1 / 0), Num 0])])
    , ("inverted bounds", "lower corner", callBad "query" [("lower", vecJson (V3 2 0 0)), ("upper", vecJson (V3 1 1 1))])
    , ("invalid limit", "integer between", callBad "query" (validBox ++ [("limit", Num 1001)]))
    , ("fractional offset", "nonnegative integer", callBad "query" (validBox ++ [("offset", Num 0.5)]))
    , ("missing endpoint", "Missing tool argument", callBad "sight" [("from", vecJson (V3 0 0 0))])
    , ("mistyped edits", "expected an edit array", callBad "compare" [("edits", Obj [])])
    , ("invalid second edit", "item 1", callBad "preview_edits" [("edits", Arr [editJson (Reseed 10), Null])])
    ] $ \(name, message, output) -> rejects name message output

onePlatform :: IO Compile.Build
onePlatform =
  right "compile platform" (Compile.compile (World 1 [block "platform" (V3 0 0 0) Solid] []))

block :: Key -> V3 -> Use -> Node
block key point role = Node key Nothing (Pose point 0) (Primitive (Block (V3 4 1 4))) "#334455" role []

call :: Compile.Build -> String -> [(String, J)] -> IO J
call build name fields = right name (dispatch build name (Obj fields))

get :: String -> J -> Maybe J
get key (Obj fields) = lookup key fields
get _ _ = Nothing

keys :: [Key] -> J
keys = Arr . map Str

partIds :: J -> [J]
partIds response = case get "parts" response of
  Just (Arr results) -> [key | part <- results, Just key <- [get "id" part]]
  _ -> []

arraySize :: Maybe J -> Int
arraySize (Just (Arr values)) = length values
arraySize _ = -1

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual =
  unless (expected == actual) (fail (label ++ ", expected " ++ show expected ++ ", got " ++ show actual))

right :: Show e => String -> Either e a -> IO a
right label = either (\problem -> fail (label ++ ", got " ++ show problem)) pure

rejects :: String -> String -> Either String J -> IO ()
rejects label fragment actual = case actual of
  Left reason -> unless (isInfixOf fragment reason) (fail (label ++ ", got " ++ show reason))
  Right value -> fail (label ++ ", got " ++ show value)
