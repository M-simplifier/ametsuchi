-- The stairs of Bellwater. Recreate harbour.json with the library.
module Main (main) where

import Ametsuchi.Types
import Ametsuchi.Codec (worldJson)
import Ametsuchi.Json (encode)
import System.IO (hSetEncoding, stdout, utf8)

main :: IO ()
main = hSetEncoding stdout utf8 >> putStrLn (encode (worldJson harbour))

harbour :: World
harbour = World 164 (coast ++ village ++ beacon ++ flotilla ++ quay) lights
  where
    lights = [Touch (house ++ "/front/0/left/glass") (V3 0 0 0) (Just "#ffcb77") False
             | house <- ["inn","weaver","watch"]]

place :: Key -> V3 -> Form -> Colour -> Node
place k p f c = Node k Nothing (Pose p 0) f c Solid []

inside :: Key -> Node -> Node
inside k n = n { parent = Just k }

turn :: Double -> Node -> Node
turn a n = n {local = (local n) {yaw=a}}

decoration :: String -> Node -> Node
decoration tag n = n {usage=Scenic,tags=[tag]}

box :: Key -> V3 -> V3 -> Colour -> Node
box k p size = place k p (Primitive (Block size))

drum :: Key -> V3 -> Double -> Double -> Colour -> Node
drum k p r h = place k p (Primitive (Cylinder r h))

coast :: [Node]
coast =
  [ decoration "water" $ box "sea" (V3 0 (-1) 1) (V3 72 1 56) "#299aa0"
  , box "quayside" (V3 (-6) (-2) (-6)) (V3 38 3 20) "#ad957e"
  , box "paving" (V3 (-6) 1 (-6)) (V3 38 0.22 20) "#e9cea0"
  , box "terrace" (V3 (-4) 1.22 (-12)) (V3 42 3.1 11) "#c49a74"
  , box "orchard" (V3 (-4) 4.32 (-12)) (V3 42 0.23 11) "#809555"
  , place "hills" (V3 (-1) (-2) (-23)) (Terrain (V3 62 14 11) 12) "#548766"
  , place "olive" (V3 (-20) 4.55 (-11.9)) (Grove 7 9 12) "#467451"
  , place "cypress" (V3 11 4.55 (-12)) (Grove 9 8 14) "#346346"
  , place "linden" (V3 (-21) 1.22 (-0.5)) (Grove 5 6 4) "#497746"
  , drum "headland" (V3 21 (-3) 5) 6 5.4 "#a38c79"
  , drum "greensward" (V3 21 2.4 5) 5.9 0.24 "#87a05a"
  , place "crossing" (V3 0 0 0) (Bridge (V3 13 1.22 2.45) (V3 15.15 2.64 2.45) 2.1) "#79513e"
  , box "landing" (V3 16.575 2.42 2.45) (V3 2.85 0.22 2.1) "#926844"
  ] ++
  [drum ("rock" ++ show i) (V3 (21+6*cos a) (-2) (5+6*sin a)) (1.35+0.4*sin (3*a))
      (2.2+0.85*cos (6*a)) "#887f78"
  | i <- [0..13::Int], let a = fromIntegral i * 0.36 - 1.6] ++
  [box ("step" ++ show i) (V3 (-3) 1.22 (0.5-0.4*t)) (V3 3.4 (3.33*t/18) 0.4) "#f3d9b5"
  | i <- [1..18::Int], let t = fromIntegral i]

village :: [Node]
village =
  [ place "ridge" (V3 (-15.4) 4.55 (-12)) (Street 4 5.2) "#eead79"
  , place "inn" (V3 (-14.5) 1.22 (-1.4)) (House (V3 6 5.3 5) 2) "#e49c62"
  , place "weaver" (V3 (-8.4) 1.22 (-1.8)) (House (V3 5 7 5) 3) "#ead7b5"
  , place "cafe" (V3 1.8 1.22 (-2.5)) (House (V3 5.2 3 5) 1) "#e78c75"
  , place "watch" (V3 8.3 1.22 (-2.7)) (House (V3 6.3 6.3 5) 2) "#f6d9a3"
  , inside "inn/roof" $ decoration "sign" $ drum "inn-mast" (V3 0 0 0) 0.064 4.7 "#503634"
  , inside "inn-mast" $ decoration "flag" $ box "pennant" (V3 (-1) 3.7 0) (V3 2 0.9 0.08) "#277984"
  ] ++
  [inside "cafe" $ decoration "awning" $ place ("canvas" ++ show i)
    (V3 (fromIntegral i * 0.56) 2.25 3.3) (Primitive (Roof (V3 0.56 0.5 1.8)))
    (if even i then "#b94233" else "#ffdfac") | i <- [-4..4::Int]] ++
  [drum ("post" ++ show i) (V3 x 1.22 1.6) 0.065 2.28 "#493633"
  | (i,x) <- zip [0::Int ..] [-0.64,4.24]]

beacon :: [Node]
beacon =
  [place "lighthouse" (V3 21 2.64 5) Group "#ffffff"] ++
  map (inside "lighthouse")
    ([drum k (V3 0 y 0) r h c | (k,y,r,h,c) <-
       [ ("foot",0,2.45,0.65,"#504453"), ("chalk",0.65,1.9,4.5,"#fff1d2")
       , ("stripe",5.15,1.9,2.3,"#c33827"), ("tower",7.45,1.9,2.2,"#fff1d2")
       , ("balcony",9.65,2.35,0.42,"#283749"), ("cap",12.17,1.65,0.33,"#263847")
       , ("copper",12.5,1.15,0.5,"#d34d33"), ("tip",13,0.11,1.55,"#253447")]]
    ++ [decoration "emissive" $ drum "lamp" (V3 0 10.07 0) 1.36 2.1 "#ffe694"
       ,box "entry" (V3 0 0.65 1.88) (V3 1.05 2.3 0.14) "#256766"]
    ++ [decoration "iron" $ drum ("frame" ++ show i)
         (V3 (1.38*cos a) 10  (1.38*sin a)) 0.07 2.2 "#283748"
       | i <- [0..7::Int],let a = fromIntegral i * pi/4])

flotilla :: [Node]
flotilla = boat "saffron" (V3 (-8) 0 12) 0.28 "#df8033"
        ++ boat "indigo" (V3 9 0 16) (-0.52) "#447292"
        ++ boat "rose" (V3 (-21) 0 8) (-0.3) "#c94c42"
  where
    boat k p a c = turn a (place k p Group c) : map (inside k)
      [box (k ++ "-hull") (V3 0 (-0.25) 0) (V3 1.7 0.82 4.8) c
      ,box (k ++ "-seat") (V3 0 0.57 0) (V3 1.5 0.11 4.5) "#f3ce99"
      ,drum (k ++ "-mast") (V3 0 0.68 0.6) 0.065 5.4 "#6b4439"
      ,decoration "sail" $ place (k ++ "-main") (V3 0 1 (-0.55)) (Primitive (Ramp (V3 0.08 4.65 2.3))) "#fff2ca"
      ,decoration "sail" $ turn pi $ place (k ++ "-jib") (V3 0 1 1.5) (Primitive (Ramp (V3 0.085 3.4 1.75))) c]

quay :: [Node]
quay =
  [place "pier" (V3 0 0 0) (Bridge (V3 (-3) 1.22 4) (V3 (-3) 0.76 14) 2.3) "#90573e"] ++
  [drum ("bollard" ++ show i) (V3 (fromIntegral i*3) 1.22 3.7) 0.18 0.68 "#594538"
    | i <- [-8..3::Int],i /= -1] ++
  [decoration "emissive" $ drum ("spark" ++ show i) (V3 (fromIntegral i*3) 1.90 3.7) 0.15 0.25 "#ffc079"
    | i <- [-8..3::Int],i /= -1]
