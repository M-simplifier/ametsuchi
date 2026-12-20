module CodecTests (tests) where

import Control.Monad (forM_, unless)
import Data.Char (chr)
import Data.List (isInfixOf)

import Ametsuchi.Codec
import Ametsuchi.Json
import Ametsuchi.Types

tests :: IO ()
tests = do
  jsonSyntax
  jsonLimits
  worldAndEditFormats
  rejectsBadFields

jsonSyntax :: IO ()
jsonSyntax = do
  let value = Obj
        [ ("texts", Arr [Str "quote \" and slash \\", Str "雨🙂", Str "\NUL\b\f\n\r\t"])
        , ("items", Arr [Obj [], Arr [], Boolean True, Boolean False, Null])
        , ("small", Num (encodeFloat 1 (-1074)))
        , ("large", Num (encodeFloat (2 ^ (53 :: Int) - 1) 971))
        ]
  equal "JSON round trip" (Right value) (decode (encode value))
  equal "literal controls and supplementary Unicode"
    (Right (Str "\NUL\b\f\n\r\t/雨🙂"))
    (decode "\"\\u0000\\b\\f\\n\\r\\t\\/\\u96e8\\ud83d\\ude42\"")
  equal "literal Unicode" (Right (Str "雨🙂")) (decode "\"雨🙂\"")
  equal "JSON whitespace and signed exponents"
    (Right (Arr [Boolean True, Num (-1.25), Num 30, Null]))
    (decode " \r\n [true,\t-125e-2,\r3E+1,null] ")
  equal "integers stay readable as JSON integers" "42" (encode (Num 42))
  case decode (encode (Num (-0.0))) of
    Right (Num valueZero) -> check "negative zero is preserved" (isNegativeZero valueZero)
    _ -> fail "negative zero must decode as a number"
  forM_
    [ "", " ", "true false", "null[]", "{\"a\": false,}", "[1,]", "[1 2]", "[,]"
    , "{a: 1}", "{\"a\", 1}", "{\"a\": 1, \"\\u0061\": 2}", "[{\"🧭\":0,\"\\ud83e\\udded\":1}]"
    , "+1", "-", "01", "-01", ".5", "1.", "1.e1", "1e", "1e+", "1_000", "0x12", "١"
    , "Infinity", "-Infinity", "NaN", "1e309", "1e-325", "1e999999999999999999999999"
    , "\"\\x20\"", "\"\\u00h0\"", "\"\\uDFFF\"", "\"\\ud83d\\u0041\"", "\"\\uD800\""
    , "\"hi\n\"", "\"unterminated", ['"', chr 0xD800, '"'], ['[', chr 0xA0, ']']
    ] $ \input -> rejects ("invalid JSON " ++ show input) (decode input)
  rejects "non-finite AST does not round trip" (decode (encode (Num (1 / 0))))

jsonLimits :: IO ()
jsonLimits = do
  let nested depth = replicate depth '[' ++ "0" ++ replicate depth ']'
      deepValue = foldr (\_ content -> Arr [content]) (Num 0) [1 :: Int .. 128]
  equal "maximum nesting" (Right deepValue) (decode (nested 128))
  rejects "nesting beyond the limit" (decode (nested 129))
  equal "maximum numeric literal length" (Right (Num 1)) (decode ("1." ++ replicate 1022 '0'))
  rejects "number longer than the limit" (decode ("1." ++ replicate 1023 '0'))
  equal "zero with large exponent" (Right (Num 0)) (decode "0e999999999999999999999999")

worldAndEditFormats :: IO ()
worldAndEditFormats = do
  let sample = "{\"version\":1,\"seed\":1,\"nodes\":[{\"id\":\"p\",\"at\":[0,0,0],\"form\":{\"type\":\"block\",\"size\":[4,1,4]},\"colour\":\"#334455\",\"use\":\"solid\"}]}"
      expectedNode = Node "p" Nothing identity (Primitive (Block (V3 4 1 4))) "#334455" Solid []
  equal "source world with defaults" (Right (World 1 [expectedNode] [])) (decode sample >>= parseWorld)

  let worldForms =
        [ Group, Primitive (Block size), Primitive (Cylinder 1 2), Primitive (Ball 1)
        , Primitive (Ramp size), Primitive (Roof size), House size 2, Grove 10 20 4
        , Bridge (V3 1 2 3) (V3 4 5 6) 2, Terrain size 4, Street 5 3.75
        ]
      placement = Pose (V3 5.25 0 (-3.5)) 1.25
      featuredNodes =
        [ Node "root" Nothing identity Group "#445566" Scenic []
        , Node "sign" (Just "root") placement (Primitive (Block size)) "#34aBCd" Trigger ["雨", "lib"]
        ]
      worldNodes = featuredNodes ++
        [ Node ("form" ++ show index) (Just "root") identity value "#777777" Solid []
        | (index, value) <- zip [0 :: Int ..] worldForms
        ]
      firstTouch = Touch "form6/wall" (V3 0.25 0 0) (Just "#984411") True
      world = World (-2147483647) worldNodes [firstTouch, Touch "sign" (V3 0 1 0) Nothing False]
  equal "world round trip for every form" (Right world) (decode (encode (worldJson world)) >>= parseWorld)
  equal "node round trip" (Right expectedNode) (decode (encode (nodeJson expectedNode)) >>= parseNode)
  equal "pose round trip" (Right placement) (decode (encode (poseJson placement)) >>= parsePose)
  equal "vector round trip" (Right size) (decode (encode (vecJson size)) >>= parseVec)
  equal "nullable root" (Right expectedNode) $
    decode "{\"id\":\"p\",\"parent\":null,\"at\":[0,0,0],\"form\":{\"type\":\"block\",\"size\":[4,1,4]},\"colour\":\"#334455\",\"use\":\"solid\"}" >>= parseNode

  forM_
    [Put expectedNode, Remove "p", Move "sign" placement, Repaint "p" "#abcdef", Retouch firstTouch, Clear "sign", Reseed 2147483647] $
    \edit -> equal ("edit round trip for " ++ show edit) (Right edit) (decode (encode (editJson edit)) >>= parseEdit)
  equal "flat retouch shape used by studio"
    (Right (Retouch (Touch "p/ridge" (V3 0 0.25 0) Nothing False)))
    (decode "{\"op\":\"retouch\",\"target\":\"p/ridge\",\"offset\":[0,0.25,0],\"tint\":null}" >>= parseEdit)
  equal "move with the default yaw" (Right (Move "p" (Pose (V3 5 10 15) 0)))
    (decode "{\"op\":\"move\",\"at\":[5,10,15],\"id\":\"p\"}" >>= parseEdit)
  equal "compiled part wire fields"
    (decode "{\"id\":\"roof/ridge\",\"owner\":\"roof\",\"at\":[0,1,0],\"yaw\":1.5,\"shape\":{\"type\":\"cylinder\",\"radius\":1,\"height\":3},\"colour\":\"#eecc99\",\"use\":\"scenic\",\"tags\":[\"ridge\"]}")
    (Right (partJson (Part "roof/ridge" "roof" (Pose (V3 0 1 0) 1.5) (Cylinder 1 3) "#eecc99" Scenic ["ridge"])))
  equal "bounds wire fields" (decode "{\"lower\":[-1,0,-1],\"upper\":[1,3,1]}")
    (Right (boundsJson (Bounds (V3 (-1) 0 (-1)) (V3 1 3 1))))
  where
    size = V3 4 2 6

rejectsBadFields :: IO ()
rejectsBadFields = do
  rejectsWith "unsupported version" "world.version" $
    decode "{\"version\":2,\"seed\":0,\"nodes\":[]}" >>= parseWorld
  rejectsWith "missing version" "world.version" $
    decode "{\"seed\":0,\"nodes\":[]}" >>= parseWorld
  rejectsWith "fractional seed" "world.seed" $
    decode "{\"version\":1,\"seed\":1.25,\"nodes\":[]}" >>= parseWorld
  rejectsWith "out-of-range seed" "edit.seed" $
    decode "{\"op\":\"reseed\",\"seed\":2147483648}" >>= parseEdit
  rejectsWith "unknown world key" "unknown property" $
    decode "{\"version\":1,\"seed\":0,\"nodes\":[],\"parts\":[]}" >>= parseWorld
  rejectsWith "duplicate keys in programmatically built JSON" "duplicate property" $
    parseWorld (Obj [("version", Num 1), ("seed", Num 0), ("seed", Num 1), ("nodes", Arr [])])
  rejectsWith "wrong nested property type" "world.nodes[0].form.size" $
    decode "{\"version\":1,\"seed\":0,\"nodes\":[{\"id\":\"p\",\"at\":[0,0,0],\"form\":{\"type\":\"block\",\"size\":[1,2]},\"colour\":\"#ffffff\",\"use\":\"solid\"}]}" >>= parseWorld
  rejectsWith "unknown form property" "node.form" $
    decode "{\"id\":\"p\",\"at\":[0,0,0],\"form\":{\"type\":\"group\",\"size\":[1,2,3]},\"colour\":\"#ffffff\",\"use\":\"solid\"}" >>= parseNode
  rejectsWith "mis-cased use" "node.use" $
    decode "{\"id\":\"p\",\"at\":[0,0,0],\"form\":{\"type\":\"ball\",\"radius\":1},\"colour\":\"#ffffff\",\"use\":\"Solid\"}" >>= parseNode
  rejectsWith "schema enforces nullability" "edit.hidden" $
    decode "{\"op\":\"retouch\",\"target\":\"p\",\"hidden\":null}" >>= parseEdit
  rejectsWith "invalid colour" "edit.colour" $
    decode "{\"op\":\"repaint\",\"id\":\"p\",\"colour\":\"#xyz456\"}" >>= parseEdit
  rejectsWith "command-specific keys" "unknown property" $
    decode "{\"op\":\"remove\",\"id\":\"p\",\"yaw\":0}" >>= parseEdit
  rejectsWith "non-finite coordinate in programmatically built JSON" "vector[1]" $
    parseVec (Arr [Num 0, Num (0 / 0), Num 1])
  rejectsWith "non-finite yaw in programmatically built JSON" "pose.yaw" $
    parsePose (Obj [("at", vecJson (V3 0 0 0)), ("yaw", Num (1 / 0))])

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual =
  check (label ++ ", expected " ++ show expected ++ ", got " ++ show actual) (expected == actual)

rejects :: Show a => String -> Either String a -> IO ()
rejects label actual = case actual of
  Left _ -> pure ()
  Right value -> fail (label ++ ", got " ++ show value)

rejectsWith :: Show a => String -> String -> Either String a -> IO ()
rejectsWith label fragment actual = case actual of
  Left reason -> check (label ++ ", got " ++ show reason) (isInfixOf fragment reason)
  Right value -> fail (label ++ ", got " ++ show value)
