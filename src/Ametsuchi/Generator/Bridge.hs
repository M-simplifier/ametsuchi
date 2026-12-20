module Ametsuchi.Generator.Bridge (bridge) where

import Ametsuchi.Generator.Common
import Ametsuchi.Types

data Crossing = Crossing
  { run :: !Double
  , rise :: !Double
  , breadth :: !Double
  , thickness :: !Double
  }

bridge :: Site -> V3 -> V3 -> Double -> [Part]
bridge root from to width
  | all finite [startX, startY, startZ, endY, vertical]
  , positive horizontal
  , positive width = deck site spanSize : boards site spanSize ++ trestles site spanSize
  | otherwise = []
  where
    V3 startX startY startZ = start
    V3 dx vertical dz = minus end start
    V3 _ endY _ = end
    (start, end) = if elevation from <= elevation to then (from, to) else (to, from)
    elevation (V3 _ y _) = y
    horizontal = planarDistance dx dz
    spanSize = Crossing horizontal vertical width (min 0.25 (0.11 * width))
    site = mark "bridge" (shift root (Pose start (atan2 dx dz)))

-- Normalising first also handles spans whose squared lengths overflow Double.
planarDistance :: Double -> Double -> Double
planarDistance dx dz
  | larger == 0 = 0
  | otherwise = larger * sqrt (1 + ratio * ratio)
  where
    larger = max (abs dx) (abs dz)
    ratio = min (abs dx) (abs dz) / larger

deck :: Site -> Crossing -> Part
deck site crossing = structure site "deck" "deck" placement geometry (shade (-0.22) (material site))
  where
    lengthZ = run crossing
    width = breadth crossing
    height = rise crossing
    depth = thickness crossing
    (placement, geometry)
      | height == 0 = (upright 0 (-depth) (lengthZ / 2), Block (V3 width depth lengthZ))
      | otherwise = (upright 0 0 (lengthZ / 2), Ramp (V3 width height lengthZ))

boards :: Site -> Crossing -> [Part]
boards root crossing = map board [0 .. count - 1]
  where
    site = mark "deck" root
    count = floor (max 1 (min 96 (run crossing / 0.38))) :: Int
    pitch = run crossing / fromIntegral count
    risePerBoard = rise crossing / fromIntegral count
    width = breadth crossing * 0.984
    skin = min 0.012 (0.14 * thickness crossing)
    board index = ornament site address "plank" placement geometry plankColour
      where
        address = "plank/" ++ show index
        number = fromIntegral index
        centreZ = (number + 0.5) * pitch
        startY = (number + 0.046) * risePerBoard
        boardLength = 0.908 * pitch
        boardRise = 0.908 * risePerBoard
        (placement, geometry)
          | boardRise > 0 = (upright 0 (startY + skin) centreZ, Ramp (V3 width boardRise boardLength))
          | otherwise = (upright 0 0 centreZ, Block (V3 width skin boardLength))
        grain = between site address (-0.13) 0.18
        plankColour = shade grain (material site)

trestles :: Site -> Crossing -> [Part]
trestles root crossing = concatMap trestle [0 .. count - 1]
  where
    site = mark "support" root
    count = floor (max 1 (min 24 (run crossing / 3.8))) :: Int
    width = breadth crossing
    footingY = -min 2.65 (0.66 * width)
    beamHeight = min 0.28 (0.11 * width)
    beamDepth = min (0.13 * run crossing) (0.15 * width)
    legWidth = min (0.72 * beamDepth) (0.13 * width)
    timber = shade (-0.31) (material site)
    trestle index = beam : map leg legs
      where
        address = "trestle/" ++ show index
        along = fromIntegral (index + 1) / fromIntegral (count + 1)
        centre = along * run crossing
        runUp = max 0 (along - (beamDepth / run crossing) / 2)
        shoulderY = runUp * rise crossing - thickness crossing
        crosspiece = branch site address (upright 0 0 centre)
        beam = ornament crosspiece "beam" "beam" (upright 0 (shoulderY - beamHeight) 0)
          (Block (V3 (0.99 * width) beamHeight beamDepth)) timber
        legs = [("left", -0.39 * width), ("right", 0.39 * width)]
        leg (side, x) = ornament crosspiece ("leg/" ++ side) "pier" (upright x footingY 0)
          (Block (V3 legWidth legHeight beamDepth)) (shade (-0.09) timber)
        legHeight = shoulderY - footingY
