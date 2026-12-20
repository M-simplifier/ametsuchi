-- | Version 1 source worlds and edits, with JSON output for compiled geometry.
module Ametsuchi.Codec
  ( worldJson, partJson, editJson, nodeJson, poseJson, vecJson, boundsJson, shapeJson, touchJson
  , parseWorld, parseNode, parseEdit, parsePose, parseVec
  ) where

import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.Char (isHexDigit)
import Data.List (find)
import qualified Data.Set as Set

import Ametsuchi.Json (J(..))
import Ametsuchi.Types

worldJson :: World -> J
worldJson (World worldSeed worldNodes worldTouches) = Obj
  [ ("version", Num 1)
  , ("seed", intJson worldSeed)
  , ("nodes", Arr (map nodeJson worldNodes))
  , ("touches", Arr (map touchJson worldTouches))
  ]

nodeJson :: Node -> J
nodeJson (Node key parentKey nodePose nodeForm nodeColour nodeUse nodeTags) = Obj $
  [("id", Str key)]
  ++ maybe [] (\value -> [("parent", Str value)]) parentKey
  ++ poseFields nodePose
  ++ [ ("form", formJson nodeForm), ("colour", Str nodeColour)
     , ("use", useJson nodeUse), ("tags", Arr (map Str nodeTags))
     ]

partJson :: Part -> J
partJson (Part key ownerKey partPose partShape partColour partUse partTags) = Obj $
  [("id", Str key), ("owner", Str ownerKey)]
  ++ poseFields partPose
  ++ [ ("shape", shapeJson partShape), ("colour", Str partColour)
     , ("use", useJson partUse), ("tags", Arr (map Str partTags))
     ]

editJson :: Edit -> J
editJson edit = Obj $ case edit of
  Put node -> command "put" [("node", nodeJson node)]
  Remove key -> command "remove" [("id", Str key)]
  Move key newPose -> command "move" (("id", Str key) : poseFields newPose)
  Repaint key newColour -> command "repaint" [("id", Str key), ("colour", Str newColour)]
  Retouch touch -> command "retouch" (touchFields touch)
  Clear key -> command "clear" [("id", Str key)]
  Reseed newSeed -> command "reseed" [("seed", intJson newSeed)]
  where command name fields = ("op", Str name) : fields

poseJson :: Pose -> J
poseJson = Obj . poseFields

poseFields :: Pose -> Fields
poseFields (Pose point angle) = [("at", vecJson point), ("yaw", Num angle)]

vecJson :: V3 -> J
vecJson (V3 x y z) = Arr [Num x, Num y, Num z]

boundsJson :: Bounds -> J
boundsJson (Bounds low high) = Obj [("lower", vecJson low), ("upper", vecJson high)]

shapeJson :: Shape -> J
shapeJson shapeValue = case shapeValue of
  Block size -> typed "block" [("size", vecJson size)]
  Cylinder radius height -> typed "cylinder" [("radius", Num radius), ("height", Num height)]
  Ball radius -> typed "ball" [("radius", Num radius)]
  Ramp size -> typed "ramp" [("size", vecJson size)]
  Roof size -> typed "roof" [("size", vecJson size)]

anchorJson :: Anchor -> J
anchorJson (Anchor key p) = Obj [("anchor",Str key),("offset",vecJson p)]

formJson :: Form -> J
formJson formValue = case formValue of
  Group -> typed "group" []
  Primitive shapeValue -> shapeJson shapeValue
  House size storeys -> typed "house" [("size", vecJson size), ("storeys", intJson storeys)]
  Grove width depth count -> typed "grove" [("width", Num width), ("depth", Num depth), ("count", intJson count)]
  Bridge from to width -> typed "bridge" [("from", vecJson from), ("to", vecJson to), ("width", Num width)]
  LinkedBridge a b width -> typed "linked-bridge"
    [("from",anchorJson a),("to",anchorJson b),("width",Num width)]
  Terrain size subdivisions -> typed "terrain" [("size", vecJson size), ("subdivisions", intJson subdivisions)]
  Street count pitch -> typed "street" [("count", intJson count), ("pitch", Num pitch)]

typed :: String -> Fields -> J
typed name fields = Obj (("type", Str name) : fields)

useJson :: Use -> J
useJson Solid = Str "solid"
useJson Scenic = Str "scenic"
useJson Trigger = Str "trigger"

touchJson :: Touch -> J
touchJson = Obj . touchFields

touchFields :: Touch -> Fields
touchFields (Touch key delta newTint isHidden) =
  [ ("target", Str key)
  , ("offset", vecJson delta)
  , ("tint", maybe Null Str newTint)
  , ("hidden", Boolean isHidden)
  ]

intJson :: Int -> J
intJson = Num . fromIntegral

-- | Decode the source format. Geometry and world references are checked when
-- the decoded world is compiled.
parseWorld :: J -> Either String World
parseWorld json = atPath "world" $ do
  fields <- asObject json
  onlyKeys ["version", "seed", "nodes", "touches"] fields
  version <- required fields "version" asFinite
  unless (version == 1) (atPath ".version" (invalid "must be 1"))
  World <$> required fields "seed" asInt
        <*> required fields "nodes" (asArray readNode)
        <*> withDefault fields "touches" (asArray readTouch) []

parseNode :: J -> Either String Node
parseNode = atPath "node" . readNode

readNode :: J -> Either String Node
readNode json = do
  fields <- asObject json
  onlyKeys ["id", "parent", "at", "yaw", "form", "colour", "use", "tags"] fields
  Node <$> required fields "id" asString
       <*> nullable fields "parent" asString
       <*> readPose fields
       <*> required fields "form" readForm
       <*> required fields "colour" asColour
       <*> required fields "use" asUse
       <*> withDefault fields "tags" (asArray asString) []

parseEdit :: J -> Either String Edit
parseEdit json = atPath "edit" $ do
  fields <- asObject json
  operation <- required fields "op" asString
  let payload names = onlyKeys ("op" : names) fields
  case operation of
    "put" -> payload ["node"] *> (Put <$> required fields "node" readNode)
    "remove" -> payload ["id"] *> (Remove <$> required fields "id" asString)
    "move" -> do
      payload ["id", "at", "yaw"]
      Move <$> required fields "id" asString <*> readPose fields
    "repaint" -> do
      payload ["id", "colour"]
      Repaint <$> required fields "id" asString <*> required fields "colour" asColour
    "retouch" -> payload touchKeys *> (Retouch <$> readTouchFields fields)
    "clear" -> payload ["id"] *> (Clear <$> required fields "id" asString)
    "reseed" -> payload ["seed"] *> (Reseed <$> required fields "seed" asInt)
    _ -> atPath ".op" (invalid ("has unknown operation " ++ show operation))

parsePose :: J -> Either String Pose
parsePose json = atPath "pose" $ do
  fields <- asObject json
  onlyKeys ["at", "yaw"] fields
  readPose fields

readPose :: Fields -> Either String Pose
readPose fields = Pose <$> required fields "at" readVec <*> withDefault fields "yaw" asFinite 0

parseVec :: J -> Either String V3
parseVec = atPath "vector" . readVec

readVec :: J -> Either String V3
readVec (Arr [x, y, z]) =
  V3 <$> atPath "[0]" (asFinite x)
     <*> atPath "[1]" (asFinite y)
     <*> atPath "[2]" (asFinite z)
readVec _ = invalid "must be an array of three numbers"

readAnchor :: J -> Either String Anchor
readAnchor json = do
  fields <- asObject json
  onlyKeys ["anchor","offset"] fields
  Anchor <$> required fields "anchor" asString <*> withDefault fields "offset" readVec (V3 0 0 0)

readForm :: J -> Either String Form
readForm json = do
  fields <- asObject json
  name <- required fields "type" asString
  let payload names = onlyKeys ("type" : names) fields
      size = required fields "size" readVec
      count = required fields "count" asInt
      width = required fields "width" asFinite
      radius = required fields "radius" asFinite
      sized constructor = payload ["size"] *> (Primitive . constructor <$> size)
  case name of
    "group" -> payload [] *> pure Group
    "block" -> sized Block
    "cylinder" -> do
      payload ["radius", "height"]
      Primitive <$> (Cylinder <$> radius <*> required fields "height" asFinite)
    "ball" -> payload ["radius"] *> (Primitive . Ball <$> radius)
    "ramp" -> sized Ramp
    "roof" -> sized Roof
    "house" -> payload ["size", "storeys"] *> (House <$> size <*> required fields "storeys" asInt)
    "grove" -> do
      payload ["width", "depth", "count"]
      Grove <$> width <*> required fields "depth" asFinite <*> count
    "bridge" -> do
      payload ["from", "to", "width"]
      Bridge <$> required fields "from" readVec <*> required fields "to" readVec <*> width
    "linked-bridge" -> do
      payload ["from","to","width"]
      LinkedBridge <$> required fields "from" readAnchor <*> required fields "to" readAnchor <*> width
    "terrain" -> payload ["size", "subdivisions"] *> (Terrain <$> size <*> required fields "subdivisions" asInt)
    "street" -> payload ["count", "pitch"] *> (Street <$> count <*> required fields "pitch" asFinite)
    _ -> atPath ".type" (invalid ("has unknown form " ++ show name))

readTouch :: J -> Either String Touch
readTouch json = do
  fields <- asObject json
  onlyKeys touchKeys fields
  readTouchFields fields

touchKeys :: [String]
touchKeys = ["target", "offset", "tint", "hidden"]

readTouchFields :: Fields -> Either String Touch
readTouchFields fields =
  Touch <$> required fields "target" asString
        <*> withDefault fields "offset" readVec (V3 0 0 0)
        <*> nullable fields "tint" asColour
        <*> withDefault fields "hidden" asBoolean False

type Fields = [(String, J)]

atPath :: String -> Either String a -> Either String a
atPath path = first (path ++)

invalid :: String -> Either String a
invalid = Left . (' ' :)

asObject :: J -> Either String Fields
asObject (Obj fields) = do
  noDuplicates Set.empty fields
  pure fields
  where
    noDuplicates _ [] = Right ()
    noDuplicates seen ((name, _):rest) = do
      when (Set.member name seen) (invalid ("contains duplicate property " ++ show name))
      noDuplicates (Set.insert name seen) rest
asObject _ = invalid "must be an object"

onlyKeys :: [String] -> Fields -> Either String ()
onlyKeys allowed fields = case find (\(name, _) -> name `notElem` allowed) fields of
  Nothing -> Right ()
  Just (name, _) -> invalid ("contains unknown property " ++ show name)

required :: Fields -> String -> (J -> Either String a) -> Either String a
required fields name reader = atPath ('.' : name) $
  maybe (invalid "is required") reader (lookup name fields)

withDefault :: Fields -> String -> (J -> Either String a) -> a -> Either String a
withDefault fields name reader fallback = atPath ('.' : name) $
  maybe (Right fallback) reader (lookup name fields)

nullable :: Fields -> String -> (J -> Either String a) -> Either String (Maybe a)
nullable fields name reader = withDefault fields name readNullable Nothing
  where
    readNullable Null = Right Nothing
    readNullable value = Just <$> reader value

asArray :: (J -> Either String a) -> J -> Either String [a]
asArray reader (Arr values) = readItems (0 :: Int) [] values
  where
    readItems _ decoded [] = Right (reverse decoded)
    readItems !index decoded (value:rest) = do
      item <- atPath ("[" ++ show index ++ "]") (reader value)
      readItems (index + 1) (item : decoded) rest
asArray _ _ = invalid "must be an array"

asString :: J -> Either String String
asString (Str value) = Right value
asString _ = invalid "must be a string"

asBoolean :: J -> Either String Bool
asBoolean (Boolean value) = Right value
asBoolean _ = invalid "must be a boolean"

asFinite :: J -> Either String Double
asFinite (Num value) | not (isInfinite value || isNaN value) = Right value
asFinite _ = invalid "must be a finite number"

asInt :: J -> Either String Int
asInt (Num value)
  | abs value <= 2147483647
  , (whole, 0) <- properFraction value = Right whole
asInt _ = invalid "must be an integer between -2147483647 and 2147483647"

asColour :: J -> Either String Colour
asColour (Str value@('#':digits)) | length digits == 6 && all isHexDigit digits = Right value
asColour _ = invalid "must be an sRGB colour of the form #RRGGBB"

asUse :: J -> Either String Use
asUse (Str "solid") = Right Solid
asUse (Str "scenic") = Right Scenic
asUse (Str "trigger") = Right Trigger
asUse _ = invalid "must be solid, scenic, or trigger"
