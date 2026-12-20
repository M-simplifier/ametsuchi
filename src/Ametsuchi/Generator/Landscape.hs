module Ametsuchi.Generator.Landscape (grove, terrain) where

import Ametsuchi.Generator.Common
import Ametsuchi.Types

data Tree = Linden | Alder | Cedar

grove :: Site -> Double -> Double -> Int -> [Part]
grove root width depth count = concatMap plant [0 .. count - 1]
  where
    site = mark "grove" root
    offsetX = sample site "placement-x"
    offsetZ = sample site "placement-z"
    treeScale = min 1 (min width depth / 13)
    plant index = tree treeSite treeScale
      where
        address = "tree/" ++ show index
        coordinate = fromIntegral index + 0.5
        -- A low-discrepancy sequence has a useful spread at every prefix length.
        u = fractional (offsetX + coordinate * 0.7548776662466927)
        v = fractional (offsetZ + coordinate * 0.5698402909980532)
        x = width * 0.91 * (bend u v - 0.5)
        z = depth * 0.91 * (bend v u - 0.5)
        turn = between (branch site address identity) "turn" 0 (2 * pi)
        treeSite = branch site address (Pose (V3 x 0 z) turn)
    fractional value = value - fromIntegral (floor value :: Int)
    bend u v = u + 0.093 * sin (2 * pi * u) * sin (pi * v)

tree :: Site -> Double -> [Part]
tree root sizeFactor = trunk : roots : crown
  where
    kind
      | speciesChoice < 0.36 = Linden
      | speciesChoice < 0.68 = Alder
      | otherwise = Cedar
    speciesChoice = sample root "kind"
    (heightMin, heightMax, stemReach, stemWidth, bark, leaves, species) = case kind of
      Linden -> (3.6, 6.4, 0.76, 0.043, "#6e5240", "#78904d", "linden")
      Alder -> (4.4, 7.2, 0.85, 0.026, "#9e8f77", "#7b9b5e", "alder")
      Cedar -> (4.8, 9.0, 0.84, 0.034, "#694b3c", "#3f695a", "cedar")
    site = mark species (mark "tree" root)
    height = sizeFactor * between site "height" heightMin heightMax
    barkColour = blend 0.90 (material site) bark
    leafColour = shade (between site "foliage-light" (-0.13) 0.13) (blend 0.34 (material site) leaves)
    trunk = structure site "trunk" "trunk" identity
      (Cylinder (height * stemWidth) (height * stemReach)) barkColour
    roots = ornament site "roots" "root" identity
      (Cylinder (height * stemWidth * 1.38) (height * 0.12)) (shade (-0.19) barkColour)
    crown = case kind of
      Linden -> roundedCrown site leafColour height 0.23 0.76
      Alder -> roundedCrown site leafColour height 0.17 0.82
      Cedar -> cedarCrown site leafColour height

roundedCrown :: Site -> Colour -> Double -> Double -> Double -> [Part]
roundedCrown root leaves height radiusRatio crownLevel = central : map lobe ([0 .. 2] :: [Int])
  where
    site = mark "foliage" root
    canopyRadius = radiusRatio * height
    centreY = crownLevel * height
    central = ornament site "crown" "crown" (upright 0 (centreY - canopyRadius) 0)
      (Ball canopyRadius) leaves
    lobe index = ornament site address "crown" (upright x (centreY + lift - radius) z)
      (Ball radius) tone
      where
        address = "crown/lobe/" ++ show index
        angle = fromIntegral index * (2 * pi / 3) + between site (address ++ "/angle") (-0.36) 0.36
        spread = canopyRadius * between site (address ++ "/spread") 0.62 0.93
        x = spread * cos angle
        z = spread * sin angle
        radius = canopyRadius * between site (address ++ "/radius") 0.55 0.81
        lift = canopyRadius * between site (address ++ "/lift") (-0.34) 0.06
        tone = shade (between site (address ++ "/light") (-0.16) 0.13) leaves

cedarCrown :: Site -> Colour -> Double -> [Part]
cedarCrown root leaves height =
  [ crown "crown" 0.70 0.15 0.31 0.25 0 (shade 0.09 leaves)
  , crown "crown/lobe/0" 0.33 0.27 0.43 0.48 0 (shade (-0.12) leaves)
  , crown "crown/lobe/1" 0.37 0.24 0.39 0.43 (pi / 2) (shade (-0.07) leaves)
  , crown "crown/lobe/2" 0.56 0.19 0.39 0.35 (pi / 4) leaves
  ]
  where
    site = mark "foliage" root
    crown name base width rise depth turn tone = ornament site name "crown"
      (Pose (V3 0 (base * height) 0) turn) (Roof (scale height (V3 width rise depth))) tone

terrain :: Site -> V3 -> Int -> [Part]
terrain root (V3 width relief depth) divisions =
  [ tile column row | column <- [0 .. divisions - 1], row <- [0 .. divisions - 1] ]
  where
    site = mark "terrain" root
    count = fromIntegral divisions
    cellWidth = width / count
    cellDepth = depth / count
    slopePhase = between site "slope-phase" 0 (2 * pi)
    ridgePhase = between site "ridge-phase" 0 (2 * pi)
    moisturePhase = between site "moisture-phase" 0 (2 * pi)
    tile column row = structure site address "ground" location dimensions tone
      where
        address = "tile/" ++ show column ++ "/" ++ show row
        u = (fromIntegral column + 0.5) / count
        v = (fromIntegral row + 0.5) / count
        location = upright ((u - 0.5) * width) 0 ((v - 0.5) * depth)
        slopeField = 0.5 + 0.5 * sin (slopePhase + pi * (1.23 * u + 0.84 * v))
        ridgeField = 0.5 + 0.5 * cos (ridgePhase + 2 * pi * (v - 0.38 * u + 0.12 * sin (3 * u)))
        moisture = 0.5 + 0.5 * sin (moisturePhase + 2 * pi * (0.65 * u - v))
        elevation = 0.11 + 0.56 * slopeField + 0.24 * ridgeField + 0.09 * moisture
        dimensions = Block (V3 cellWidth (relief * elevation) cellDepth)
        tone = shade (0.23 * (elevation - 0.5) + between site address (-0.031) 0.031)
          (blend (0.14 * moisture) (material site) "#648166")
