-- | Render compiled parts in portable, self-contained formats.
-- The input order determines interchange indices. Part IDs remain the stable keys.
module Ametsuchi.Export
  ( gltf
  , obj
  , plan
  ) where

import Ametsuchi.Codec (boundsJson, partJson, vecJson)
import Ametsuchi.Export.Plan (plan)
import Ametsuchi.Geometry (bounds, triangles)
import Ametsuchi.Json (J (..), encode)
import Ametsuchi.Types
  ( Bounds (..), Colour, Part (..), Pose (..), Shape (..), V3 (..)
  , at, identity, minus, rotate, scale
  )
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, digitToInt, isHexDigit, toLower)
import Data.List (mapAccumL)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Word (Word8, Word16)
import Numeric (showHex)

-- | Single-file glTF 2.0 with an embedded geometry buffer. Detail sets the
-- number of sides for curved shapes, clamped by 'triangles'. Node transforms
-- size and place each part using a shared mesh for each primitive shape.
gltf :: Int -> [Part] -> String
gltf detail parts = encode (Obj (sceneFields ++ geometryFields)) ++ "\n"
 where
  templates = Map.fromList
    [ (kind, part { shape = templateShape kind })
    | part <- parts
    , let (kind, _) = meshTemplate (shape part)
    ]
  packed = Map.mapMaybe (packPart detail) templates
  meshNumbers = Map.fromAscList (zip (Map.keys packed) [0 ..])
  placed = mapMaybe resolve parts
  resolve part = do
    let (kind, dimensions) = meshTemplate (shape part)
    geometry <- Map.lookup kind meshNumbers
    pure (PlacedMesh part geometry dimensions)
  sceneFields =
    [ ("asset", Obj [("version", Str "2.0"), ("generator", Str "Ametsuchi")])
    , ("scene", integer (0 :: Int))
    , ("scenes", Arr [Obj (("name", Str "Ametsuchi") : roots)])
    ]
  roots = [("nodes", Arr (zipWith (\index _ -> integer index) [0 :: Int ..] placed))
          | not (null placed)]
  colours = Set.toAscList (Set.fromList [materialColour (paint part) | PlacedMesh part _ _ <- placed])
  palette = Map.fromList (zip colours [0 :: Int ..])
  (bufferLength, locations) = mapAccumL locate 0 (Map.elems packed)
  geometryFields = case locations of
    [] -> []
    _ ->
      [ ("nodes", Arr (zipWith nodeJson [0 ..] placed))
      , ("meshes", Arr (map (meshJson palette) placed))
      , ("materials", Arr (map materialJson colours))
      , ("bufferViews", Arr (concatMap bufferViews locations))
      , ("accessors", Arr (concat (zipWith accessors [0 ..] (Map.elems packed))))
      , ("buffers", Arr [Obj
          [ ("byteLength", integer bufferLength)
          , ("uri", Str ("data:application/octet-stream;base64," ++ base64 payload))
          ]])
      ]
  payload = B.toLazyByteString (foldMap packedBytes locations)

integer :: Integral a => a -> J
integer = Num . fromIntegral

data MeshTemplate = BlockMesh | CylinderMesh | BallMesh | RampMesh | RoofMesh
  deriving (Eq, Ord)

data PlacedMesh = PlacedMesh !Part !Int !V3

meshTemplate :: Shape -> (MeshTemplate, V3)
meshTemplate form = case form of
  Block dimensions -> (BlockMesh, dimensions)
  Cylinder radius height -> (CylinderMesh, V3 radius height radius)
  Ball radius -> (BallMesh, V3 radius radius radius)
  Ramp dimensions -> (RampMesh, dimensions)
  Roof dimensions -> (RoofMesh, dimensions)

templateShape :: MeshTemplate -> Shape
templateShape kind = case kind of
  BlockMesh -> Block (V3 1 1 1)
  CylinderMesh -> Cylinder 1 1
  BallMesh -> Ball 1
  RampMesh -> Ramp (V3 1 1 1)
  RoofMesh -> Roof (V3 1 1 1)

nodeJson :: Int -> PlacedMesh -> J
nodeJson mesh (PlacedMesh part _ dimensions) = Obj
  [ ("name", Str (partId part))
  , ("mesh", integer mesh)
  , ("translation", vecJson origin)
  , ("rotation", Arr (map Num [0, sin half, 0, cos half]))
  , ("scale", vecJson dimensions)
  , ("extras", Obj [("ametsuchi", partJson part), ("bounds", boundsJson (bounds part))])
  ]
 where
  Pose origin angle = pose part
  half = angle / 2

materialColour :: Colour -> Colour
materialColour colourText@('#' : digits)
  | length digits == 6 && all isHexDigit digits = map toLower colourText
materialColour _ = "#a0a0a0"

materialJson :: Colour -> J
materialJson colourText = Obj
  [ ("name", Str colourText)
  , ("pbrMetallicRoughness", Obj
      [ ("baseColorFactor", Arr (map Num (linearRGB colourText ++ [1])))
      , ("metallicFactor", Num 0)
      , ("roughnessFactor", Num 0.85)
      ])
  ]
 where
  linearRGB ['#', r, rr, g, gg, b, bb] = map toLinear [(r, rr), (g, gg), (b, bb)]
  linearRGB _ = [0.35, 0.35, 0.35]
  toLinear (hi, lo)
    | sample <= 0.04045 = sample / 12.92
    | otherwise = ((sample + 0.055) / 1.055) ** 2.4
   where
    sample = fromIntegral (16 * digitToInt hi + digitToInt lo) / 255

type Triangle = (V3, V3, V3)
type Vertex = (V3, V3)  -- Position and normal, both in the part's frame.

data Packed = Packed
  { vertexCount :: !Int
  , indexCount :: !Int
  , meshBounds :: !Bounds
  , vertexBytes :: !B.Builder
  , indexBytes :: !B.Builder
  }

packPart :: Int -> Part -> Maybe Packed
packPart detail part = case localTriangles detail part of
  [] -> Nothing
  faces@((first, _, _) : _) ->
    let corner = floatPrecision first
        initial = Packed 0 0 (Bounds corner corner) mempty mempty
        (_, packed) = List.foldl' (packFace (shape part)) (Map.empty, initial) faces
    in Just packed

localTriangles :: Int -> Part -> [Triangle]
localTriangles detail part = triangles detail (part { pose = identity })

packFace :: Shape -> (Map.Map Vertex Word16, Packed) -> Triangle
         -> (Map.Map Vertex Word16, Packed)
packFace form initial face = List.foldl' packVertex initial (triangleVertices form face)

packVertex :: (Map.Map Vertex Word16, Packed) -> Vertex -> (Map.Map Vertex Word16, Packed)
packVertex (known, packed) (point, normal) = case Map.lookup vertex known of
  Just index -> (known, appendIndex index packed)
  Nothing ->
    let index = fromIntegral (vertexCount packed)
        added = packed
          { vertexCount = vertexCount packed + 1
          , vertexBytes = vertexBytes packed <> packedVector storedPoint <> packedVector storedNormal
          , meshBounds = extend (meshBounds packed) storedPoint
          }
    in (Map.insert vertex index known, appendIndex index added)
 where
  -- The largest mesh from 'triangles' has 64 longitude sides and 32 latitude
  -- bands. Even before welding, it uses fewer than 65535 vertices.
  storedPoint = floatPrecision point
  storedNormal = floatPrecision normal
  vertex = (storedPoint, storedNormal)
  appendIndex index current = current
    { indexCount = indexCount current + 1
    , indexBytes = indexBytes current <> B.word16LE index
    }

triangleVertices :: Shape -> Triangle -> [Vertex]
triangleVertices form (a, b, c) = [(point, normalAt point) | point <- [a, b, c]]
 where
  faceNormal = unit (cross (minus b a) (minus c a))
  normalAt = case form of
    Ball radius -> unit . (`minus` V3 0 radius 0)
    Cylinder _ _ | not (level a b && level a c) -> \(V3 x _ z) -> unit (V3 x 0 z)
    _ -> const faceNormal
  level (V3 _ y _) (V3 _ h _) = y == h

cross :: V3 -> V3 -> V3
cross (V3 x y z) (V3 a b c) = V3 (y * c - z * b) (z * a - x * c) (x * b - y * a)

unit :: V3 -> V3
unit (V3 x y z)
  | largest == 0 = V3 0 1 0
  | otherwise = scale (recip (sqrt (a * a + b * b + c * c))) (V3 a b c)
 where
  largest = max (abs x) (max (abs y) (abs z))
  a = x / largest
  b = y / largest
  c = z / largest

packedVector :: V3 -> B.Builder
packedVector (V3 x y z) = foldMap (B.floatLE . realToFrac) [x, y, z]

floatPrecision :: V3 -> V3
floatPrecision (V3 x y z) = V3 (roundComponent x) (roundComponent y) (roundComponent z)
 where
  roundComponent component = realToFrac (realToFrac component :: Float)

extend :: Bounds -> V3 -> Bounds
extend (Bounds (V3 ax ay az) (V3 bx by bz)) (V3 x y z) =
  Bounds (V3 (min ax x) (min ay y) (min az z)) (V3 (max bx x) (max by y) (max bz z))

data Located = Located !Int !Packed

locate :: Int -> Packed -> (Int, Located)
locate offset packed = (offset + vertexLength packed + indexLength packed + padding packed, Located offset packed)

vertexLength, indexLength, padding :: Packed -> Int
vertexLength packed = 24 * vertexCount packed -- Two FLOAT VEC3s per vertex.
indexLength packed = 2 * indexCount packed -- One unsigned short per index.
padding packed = indexLength packed `mod` 4 -- Keep the next view on a four-byte boundary.

packedBytes :: Located -> B.Builder
packedBytes (Located _ packed) = vertexBytes packed <> indexBytes packed <> pad
 where
  pad = if padding packed == 0 then mempty else B.word16LE 0

bufferViews :: Located -> [J]
bufferViews (Located offset packed) =
  [ Obj (view offset (vertexLength packed) 34962 ++ [("byteStride", Num 24)])
  , Obj (view (offset + vertexLength packed) (indexLength packed) 34963)
  ]
 where
  view :: Int -> Int -> Int -> [(String, J)]
  view start count targetType =
    [ ("buffer", Num 0)
    , ("byteOffset", integer start)
    , ("byteLength", integer count)
    , ("target", integer targetType)
    ]

accessors :: Int -> Packed -> [J]
accessors mesh packed =
  [ Obj (attribute 0 ++ [("min", vecJson lo), ("max", vecJson hi)])
  , Obj (attribute 12)
  , Obj
      [ ("bufferView", integer (2 * mesh + 1))
      , ("componentType", Num 5123)
      , ("count", integer (indexCount packed))
      , ("type", Str "SCALAR")
      ]
  ]
 where
  Bounds lo hi = meshBounds packed
  attribute :: Int -> [(String, J)]
  attribute offset =
    [ ("bufferView", integer (2 * mesh))
    , ("byteOffset", integer offset)
    , ("componentType", Num 5126)
    , ("count", integer (vertexCount packed))
    , ("type", Str "VEC3")
    ]

meshJson :: Map.Map Colour Int -> PlacedMesh -> J
meshJson palette (PlacedMesh part mesh _) = Obj
  [ ("name", Str (partId part))
  , ("primitives", Arr [Obj
      [ ("attributes", Obj [("POSITION", integer (3 * mesh)), ("NORMAL", integer (3 * mesh + 1))])
      , ("indices", integer (3 * mesh + 2))
      , ("material", integer (Map.findWithDefault 0 (materialColour (paint part)) palette))
      , ("mode", Num 4)
      ]])
  ]

base64 :: BL.ByteString -> String
base64 input = case BL.uncons input of
  Nothing -> []
  Just (a, trailing) -> code (a `shiftR` 2) : afterFirst a trailing
 where
  afterFirst a trailing = case BL.uncons trailing of
    Nothing -> [code (second a 0), '=', '=']
    Just (b, remaining) -> code (second a b) : afterSecond b remaining
  afterSecond b remaining = case BL.uncons remaining of
    Nothing -> [code (third b 0), '=']
    Just (c, rest) -> code (third b c) : code (c .&. 63) : base64 rest
  second a b = ((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4)
  third b c = ((b .&. 15) `shiftL` 2) .|. (c `shiftR` 6)
  code :: Word8 -> Char
  code n
    | n < 26 = chr (65 + fromIntegral n)
    | n < 52 = chr (97 + fromIntegral n - 26)
    | n < 62 = chr (48 + fromIntegral n - 52)
    | n == 62 = '+'
    | otherwise = '/'

-- | Wavefront OBJ in world space, with normals and per-part source comments.
-- Use 'gltf' for portable materials and node transforms.
obj :: Int -> [Part] -> String
obj detail parts = "# Ametsuchi Wavefront OBJ\n" ++ concat objects
 where
  (_, objects) = mapAccumL renderPart (1 :: Integer) parts
  renderPart fromIndex part =
    let faces = localTriangles detail part
        (nextIndex, linesOfMesh) = mapAccumL (renderFace part) fromIndex faces
        source = "# " ++ encode (partJson part) ++ "\no " ++ concatMap nameChar (partId part) ++ "\n"
    in (nextIndex, source ++ concat linesOfMesh)
  renderFace part fromIndex face =
    (fromIndex + 3, unlines (concatMap coordinates vertices ++ ["f " ++ unwords references]))
   where
    vertices = triangleVertices (shape part) face
    coordinates (point, normal) =
      [ "v " ++ triple (at (pose part) point)
      , "vn " ++ triple (rotate (yaw (pose part)) normal)
      ]
    references = [show index ++ "//" ++ show index | index <- [fromIndex .. fromIndex + 2]]
  triple (V3 x y z) = unwords (map show [x, y, z])
  nameChar c
    | ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z') || ('0' <= c && c <= '9') || c == '-' = [c]
    | otherwise = '_' : showHex (fromEnum c) "_"
