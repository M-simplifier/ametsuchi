module ExportTests (tests) where

import Ametsuchi.Export (gltf, obj, plan)
import Ametsuchi.Json (J (..), decode)
import Ametsuchi.Types
import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Data.Word (Word8, Word32)
import GHC.Float (castWord32ToFloat)

tests :: IO ()
tests = do
  empty <- either fail pure (decode (gltf 24 []))
  check "The empty scene still declares glTF 2.0"
    ((field "asset" empty >>= field "version") == Just (Str "2.0"))
  check "The empty scene has no empty buffer" (field "buffers" empty == Nothing)
  interchange
  preview

block, ball :: Part
block = Part "house/body" "house" (Pose (V3 10 5 20) (pi / 2)) (Block (V3 4 2 6)) "#808080" Solid ["stone & <wood>"]
ball = Part "lamp" "lamp" (Pose (V3 11 7 21) 0) (Ball 0.25) "#808080" Trigger ["light"]

interchange :: IO ()
interchange = do
  let moon = ball { partId = "moon", owner = "moon", shape = Ball 3 }
  scene <- either fail pure (decode (gltf 5 [block, ball, moon]))
  case (field "nodes" scene, field "buffers" scene, field "materials" scene, field "accessors" scene) of
    (Just (Arr [placed, lamp, third]), Just (Arr [buffer]), Just (Arr [shared]), Just (Arr (positionInfo : _))) -> do
      check "Part translations use the source pose" (field "translation" placed == Just (vector 10 5 20))
      check "Node scales apply positive source dimensions"
        (field "scale" placed == Just (vector 4 2 6) && field "scale" third == Just (vector 3 3 3))
      check "The yaw quaternion turns +Z towards +X"
        (case field "rotation" placed of
          Just (Arr [Num 0, Num s, Num 0, Num w]) -> near (2 * s * w) 1 && near (w * w - s * s) 0
          _ -> False)
      check "The first node resolves to the owning source ID"
        ((field "extras" placed >>= field "ametsuchi" >>= field "owner") == Just (Str "house"))
      check "Trigger metadata survives rendering"
        ((field "extras" lamp >>= field "ametsuchi" >>= field "use") == Just (Str "trigger"))
      check "The middle-grey base color has the expected linear channels"
        (case field "pbrMetallicRoughness" shared >>= field "baseColorFactor" of
          Just (Arr [Num r, Num g, Num b, Num 1]) -> all (near 0.2158605) [r, g, b]
          _ -> False)
      check "POSITION bounds use the unit mesh's local coordinates"
        (field "min" positionInfo == Just (vector (-0.5) 0 (-0.5)) && field "max" positionInfo == Just (vector 0.5 1 0.5))
      check "Balls of different sizes share geometry references"
        (case field "meshes" scene of
          Just (Arr [_, a, b]) -> case (field "primitives" a, field "primitives" b) of
            (Just (Arr [pa]), Just (Arr [pb])) -> pa == pb
            _ -> False
          _ -> False)
      case bufferData buffer of
        Nothing -> fail "Missing base64 geometry"
        Just bytes -> do
          check "Embedded binary matches the buffer length"
            (field "byteLength" buffer == Just (Num (fromIntegral (length bytes))))
          check "The first bottom corner and normal are little-endian floats"
            (floats (take 24 bytes) == Just [-0.5, 0, -0.5, 0, -1, 0])
    _ -> fail "Expected three nodes, one buffer and one shared material"
  let wavefront = lines (obj 5 [block])
  check "OBJ emits a named object and 12 faces"
    (any ("o " `isPrefixOf`) wavefront && length (filter ("f " `isPrefixOf`) wavefront) == 12)
  check "OBJ includes normals and metadata"
    (any ("vn " `isPrefixOf`) wavefront && any ("\"owner\":\"house\"" `isInfixOf`) wavefront)

preview :: IO ()
preview = do
  let svg = plan [block, ball]
  check "SVG includes an exact circular symbol and a polygon" (all (`isInfixOf` svg) ["<circle", "<polygon"])
  check "SVG retains the ID and source of every part"
    (all (`isInfixOf` svg) ["data-part-id=\"house/body\"", "data-owner=\"house\"", "data-part-id=\"lamp\""])
  check "SVG explains both horizontal world axes" (all (`isInfixOf` svg) ["+X", "+Z"])
  check "SVG escapes markup in an arbitrary label" ("stone &amp; &lt;wood&gt;" `isInfixOf` svg)
  check "An empty plan reads as an empty scene" ("No visible parts" `isInfixOf` plan [])

check :: String -> Bool -> IO ()
check message condition = unless condition (fail message)

near :: Double -> Double -> Bool
near a b = abs (a - b) < 1e-6

field :: String -> J -> Maybe J
field key (Obj entries) = lookup key entries
field _ _ = Nothing

vector :: Double -> Double -> Double -> J
vector x y z = Arr (map Num [x, y, z])

bufferData :: J -> Maybe [Word8]
bufferData buffer = do
  Str uri <- field "uri" buffer
  encoded <- stripPrefix "data:application/octet-stream;base64," uri
  decodeBase64 encoded

decodeBase64 :: String -> Maybe [Word8]
decodeBase64 [] = Just []
decodeBase64 [a, b, '=', '='] = do
  bits <- sextets [a, b]
  pure [fromIntegral (bits `div` 16)]
decodeBase64 [a, b, c, '='] = do
  bits <- sextets [a, b, c]
  let value = bits `div` 4
  pure (map fromIntegral [value `div` 256, value `mod` 256])
decodeBase64 (a : b : c : d : rest) = do
  bits <- sextets [a, b, c, d]
  trailing <- decodeBase64 rest
  pure (map fromIntegral [bits `div` 65536, bits `div` 256 `mod` 256, bits `mod` 256] ++ trailing)
decodeBase64 _ = Nothing

sextets :: String -> Maybe Int
sextets chars = do
  digits <- traverse (\c -> lookup c alphabet) chars
  pure (foldl (\number digit -> 64 * number + digit) 0 digits)
 where
  alphabet = zip (['A'..'Z'] ++ ['a'..'z'] ++ ['0'..'9'] ++ "+/") [0 .. 63]

floats :: [Word8] -> Maybe [Float]
floats [] = Just []
floats (a : b : c : d : rest) =
  let word = sum (zipWith weighted [a, b, c, d] [1, 256, 65536, 16777216])
  in (castWord32ToFloat word :) <$> floats rest
 where
  weighted :: Word8 -> Word32 -> Word32
  weighted digit weight = fromIntegral digit * weight
floats _ = Nothing
