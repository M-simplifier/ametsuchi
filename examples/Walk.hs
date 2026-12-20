-- Generate a walkable stepping-stone route across a lagoon.
module Main (main) where

import Ametsuchi.Codec (worldJson)
import Ametsuchi.Design
import Ametsuchi.Json (encode)
import Ametsuchi.Route (PathTopology (OpenPath), pathLength, spline)
import Ametsuchi.Types (Colour, Form (..), Key, Node (..), Pose (..), Shape (..), Touch (..), Use (..), V3 (..), World)
import Data.Bifunctor (first)

main :: IO ()
main = either (fail . unlines) (putStrLn . encode . worldJson) lagoon

lagoon :: Either [String] World
lagoon = do
  route <- checked (spline OpenPath 48 waypoints)
  let length' = pathLength route
  paving <- checked (regularStations (Spacing 0 1.8 (floor (length' / 1.8) + 1)))
  startingRail <- checked (regularStations (Spacing 0.6 1.8 4))
  finishingRail <- checked (regularStations (Spacing (length' - 6) 1.8 4))
  trail <- checked (placeAlong "trail" route paving stonePlot)
  firstRail <- checked (placeAlong "bank-rail" route startingRail railPlot)
  lastRail <- checked (placeAlong "lookout-rail" route finishingRail railPlot)
  trees <- checked (placeAlong "avenue" route treeStations treePlot)
  entrances <- checked (placeAlong "walk" route [Station "begin" 0] [spawnMark])
  destination <- checked (placeAlong "walk" route [Station "lookout" length'] lookoutPlot)
  let patina = Touch (placedId "trail" "5" "island") (V3 0 0 0) (Just "#ced1a8") False
  assembleWorld 37 [lagoonFloor, trail, firstRail, lastRail, trees, entrances, destination] [patina]
  where
    checked :: Show e => Either e a -> Either [String] a
    checked = first (pure . show)

waypoints :: [V3]
waypoints =
  [ V3 (-9) 0 (-16)
  , V3 (-9) 0 (-9)
  , V3 (-4) 0 (-3)
  , V3 3 0 1
  , V3 6 0 8
  , V3 12 0 12
  , V3 18 0 12
  ]

treeStations :: [Station]
treeStations =
  [ Station "willows" 9, Station "reeds" 14, Station "channel" 20
  , Station "bend" 27, Station "shallows" 33, Station "mosaic" 38
  ]

lagoonFloor :: [Node]
lagoonFloor =
  [ block "water" (V3 4 (-0.55) (-2)) (V3 51 0.4 47) "#376d79" Scenic ["water"]
  , root "west-bank" (V3 (-9) (-0.6) (-17.4)) 0 (Cylinder 4.6 1.02) "#637f6d" Solid ["bank"]
  , root "east-bank" (V3 18.4 (-0.6) 12) 0 (Cylinder 4.75 1.02) "#6e8164" Solid ["bank"]
  , root "salt-island" (V3 (-10) (-0.36) 9) 0 (Cylinder 3.7 0.7) "#63816d" Solid ["island"]
  , root "low-island" (V3 12 (-0.43) (-14)) 0 (Cylinder 3.1 0.53) "#526f64" Solid ["island"]
  , root "outer-island" (V3 20 (-0.4) 2) 0 (Cylinder 2.65 0.61) "#627f73" Solid ["island"]
  ]

stonePlot :: [Node]
stonePlot =
  [ root "island" (V3 0 (-0.16) 0) 0 (Cylinder 1.12 0.58) "#b4b7a0" Solid ["island", "walkable"]
  , root "left-step" (V3 (-0.21) 0.42 (-0.32)) 0.14 (Block (V3 0.11 0.016 0.24)) "#ffe6a8" Scenic ["trail-mark"]
  , root "right-step" (V3 0.21 0.42 0.32) (-0.14) (Block (V3 0.11 0.016 0.24)) "#ffe6a8" Scenic ["trail-mark"]
  ]

railPlot :: [Node]
railPlot = rails "left" (-0.88) ++ rails "right" 0.88
  where
    rails side x =
      [ block (side ++ "-post") (V3 x 0.42 0) (V3 0.1 0.68 0.13) "#394a50" Scenic ["rail"]
      , block (side ++ "-top") (V3 x 1.04 0) (V3 0.105 0.08 1.84) "#bd7957" Scenic ["rail"]
      ]

treePlot :: [Node]
treePlot = tree "left" (-2.65) (-0.51) 1.78 "#789e63" ++ tree "right" 2.8 0.48 2.25 "#9ead6c"
  where
    tree side x z height foliage =
      [ root (side ++ "-mound") (V3 x (-0.35) z) 0 (Cylinder 0.67 0.58) "#647b58" Solid ["island"]
      , root trunk (V3 x 0.23 z) 0 (Cylinder 0.105 height) "#6a5041" Scenic ["tree"]
      , child (side ++ "-crown") trunk (V3 0 (height - 0.34) 0) (Ball 0.73) foliage
      , child (side ++ "-branch") trunk (V3 (-0.37) (height - 0.49) 0.18) (Ball 0.43) "#a3b887"
      ]
      where trunk = side ++ "-trunk"
    child key p point geometry paint =
      (root key point 0 geometry paint Scenic ["tree"]) { parent = Just p }

spawnMark :: Node
spawnMark = block "spawn" (V3 0 0.43 0) (V3 0.38 0.02 0.38) "#e4ebc7" Trigger ["spawn"]

lookoutPlot :: [Node]
lookoutPlot =
  [ block "left-pier" (V3 (-1.55) 0.42 0.9) (V3 0.23 2.82 0.35) "#ad7156" Solid ["lookout"]
  , block "right-pier" (V3 1.55 0.42 0.9) (V3 0.23 2.82 0.35) "#ad7156" Solid ["lookout"]
  , block "lintel" (V3 0 3.16 0.9) (V3 3.65 0.2 0.46) "#723f3c" Solid ["lookout"]
  , block "copper-line" (V3 0 3.36 0.9) (V3 3.24 0.08 0.23) "#e3ae6e" Scenic ["lookout"]
  , root "beacon" (V3 0 3.44 0.9) 0 (Ball 0.24) "#ffeac3" Scenic ["lookout"]
  , block "arrival" (V3 0 0.43 0) (V3 0.56 0.02 0.56) "#f5c581" Trigger ["goal"]
  ]

block :: Key -> V3 -> V3 -> Colour -> Use -> [String] -> Node
block key point dimensions = root key point 0 (Block dimensions)

root :: Key -> V3 -> Double -> Shape -> Colour -> Use -> [String] -> Node
root key point angle geometry paint purpose labels =
  Node key Nothing (Pose point angle) (Primitive geometry) paint purpose labels
