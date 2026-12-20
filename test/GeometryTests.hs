module GeometryTests (tests) where

import Ametsuchi.Geometry (bounds, segmentHit, topAt, triangles)
import Ametsuchi.Types
import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map

tests :: IO ()
tests = do
  analyticHeights
  analyticSegments
  closedTransformedRim
  queryLaws
  meshLaws

analyticHeights :: IO ()
analyticHeights = do
  let placement = Pose (V3 10 5 20) (pi / 2)
      size = V3 4 3 6
      placed = partAt placement
      block = placed (Block size)
      ramp = placed (Ramp size)
      roof = placed (Roof size)
      ball = placed (Ball 2)
      cylinder = placed (Cylinder 2 3)
  let Bounds lo hi = bounds block
  checkPoint "rotated bounds minimum" (V3 7 5 18) lo
  checkPoint "rotated bounds maximum" (V3 13 8 22) hi
  check "the ramp and gable have a full base rectangle"
    (bounds block == bounds ramp && bounds block == bounds roof)
  check "ball bounds are yaw-invariant"
    (bounds ball == Bounds (V3 8 5 18) (V3 12 9 22))
  checkNumber "block top" (Just 8) (topAt block 10 20)
  checkNumber "ramp rises along world +X after yaw" (Just 7.5) (topAt ramp 12 21.5)
  checkNumber "ramp slope approaches base at -Z" (Just 5.5) (topAt ramp 8 21.5)
  checkNumber "outside rotated ramp width" Nothing (topAt ramp 10 22.5)
  checkNumber "gable ridge" (Just 8) (topAt roof 10 21.5)
  checkNumber "gable rise on both sides" (Just 6) (topAt roof 12 21.5)
  checkNumber "gable eave on the opposite slope" (Just 6) (topAt roof 8 21.5)
  checkNumber "cylinder rim" (Just 8) (topAt cylinder 12 20)
  checkNumber "circle excludes its AABB corner" Nothing (topAt cylinder 12 22)
  checkNumber "ball apex" (Just 9) (topAt ball 10 20)
  checkNumber "ball height on the equator" (Just 7) (topAt ball 12 20)
  checkNumber "ball height away from the pole" (Just 8) (topAt ball (10 + sqrt 3) 20)
  checkNumber "off-axis cylinder rim stays closed" (Just 1)
    (topAt (partAt identity (Cylinder 221 1)) 21 220)
  checkNumber "one unit past that cylinder rim is outside" Nothing
    (topAt (partAt identity (Cylinder 221 1)) 22 220)
  checkNumber "non-finite horizontal query" Nothing (topAt block (0 / 0) 20)

analyticSegments :: IO ()
analyticSegments = do
  let atOrigin = partAt identity
      block = atOrigin (Block (V3 2 2 2))
      cylinder = atOrigin (Cylinder 5 2)
      ball = atOrigin (Ball 2)
      ramp = atOrigin (Ramp (V3 4 3 6))
      roof = atOrigin (Roof (V3 4 3 6))
      crosses p a b = segmentHit a b p
  checkNumber "block entry" (Just 0.4)
    (crosses block (V3 (-5) 1 0) (V3 5 1 0))
  checkNumber "contact at end of segment" (Just 1)
    (crosses block (V3 5 1 0) (V3 1 1 0))
  checkNumber "contact at start of segment" (Just 0)
    (crosses block (V3 (-1) 0 (-1)) (V3 (-2) 0 (-2)))
  checkNumber "parallel segment on closed face" (Just 0.4)
    (crosses block (V3 (-5) 2 1) (V3 5 2 1))
  checkNumber "parallel segment outside face" Nothing
    (crosses block (V3 (-5) 2.000001 1) (V3 5 2.000001 1))
  checkNumber "entry through cylinder cap" (Just 0.25)
    (crosses cylinder (V3 1 3 1) (V3 1 (-1) 1))
  checkNumber "cylinder tangent" (Just 0.5)
    (crosses cylinder (V3 (-8) 1 5) (V3 8 1 5))
  checkNumber "oblique cylinder tangent at (3, 1, 4)" (Just 0.5)
    (crosses cylinder (V3 (-41) 1 37) (V3 47 1 (-29)))
  let wideCylinder = atOrigin (Cylinder 45 2)
  checkNumber "distant oblique cylinder tangent at (27, 1, 36)" (Just 0.5)
    (crosses wideCylinder (V3 (-360000009) 1 270000063) (V3 360000063 1 (-269999991)))
  checkNumber "off-axis cylinder starts on its rim" (Just 0)
    (crosses (atOrigin (Cylinder 221 2)) (V3 21 1 220) (V3 22 1 220))
  checkNumber "off-axis cylinder ends on its rim" (Just 1)
    (crosses (atOrigin (Cylinder 221 2)) (V3 22 1 220) (V3 21 1 220))
  checkNumber "separate cap and radial intervals" Nothing
    (crosses cylinder (V3 (-9) 1 0) (V3 0 7 0))
  checkNumber "point on ball base" (Just 1)
    (crosses ball (V3 0 (-9) 0) (V3 0 0 0))
  checkNumber "sphere tangent far from both endpoints" (Just 0.5)
    (crosses ball (V3 (-1e8) 2 2) (V3 1e8 2 2))
  checkNumber "near-tangent sphere miss" Nothing
    (crosses ball (V3 (-1e8) 2 2.000001) (V3 1e8 2 2.000001))
  checkNumber "sphere start inside" (Just 0)
    (crosses ball (V3 0 2 0) (V3 10 2 0))
  checkNumber "ramp slope entry" (Just 0.65)
    (crosses ramp (V3 0 2.25 (-5)) (V3 0 2.25 5))
  checkNumber "ramp excludes the high part of its bounding box" Nothing
    (crosses ramp (V3 (-5) 1.5 (-2)) (V3 5 1.5 (-2)))
  checkNumber "gable first slope" (Just 0.35)
    (crosses roof (V3 0 1.5 (-5)) (V3 0 1.5 5))
  checkNumber "gable second slope" (Just 0.35)
    (crosses roof (V3 0 1.5 5) (V3 0 1.5 (-5)))
  checkNumber "segment passes through gable ridge" (Just 0.5)
    (crosses roof (V3 0 3 5) (V3 0 3 (-5)))
  checkNumber "non-finite segment query" Nothing
    (crosses block (V3 0 0 (1 / 0)) (V3 0 0 0))
  forM_ [1e-200, 1e200] $ \radius -> do
    let scaledBall = atOrigin (Ball radius)
    checkNumber "ball length scaling avoids squared underflow and overflow" (Just 0.25)
      (crosses scaledBall (V3 (-2 * radius) radius 0) (V3 (2 * radius) radius 0))

closedTransformedRim :: IO ()
closedTransformedRim = do
  let placement = Pose (V3 11 (-3) 5) 0.1
      w = 4
      h = 3
      d = 6
      ramp = partAt placement (Ramp (V3 w h d))
      roof = partAt placement (Roof (V3 w h d))
      V3 x y z = at placement (V3 0 0 (-d / 2))
      V3 outsideX _ outsideZ = at placement (V3 0 0 (-d / 2 - 1e-7))
  forM_ [ramp, roof] $ \part -> do
    checkNumber "placed low rim retains its base height" (Just y) (topAt part x z)
    checkNumber "vertical segment touches placed low rim" (Just 0.5)
      (segmentHit (V3 x (y + 3) z) (V3 x (y - 3) z) part)
    checkNumber "position beyond placed low rim is outside" Nothing
      (topAt part outsideX outsideZ)
  let cylinder = partAt (Pose (V3 0 5 0) 0) (Cylinder 1 0.2)
      cap = V3 0 5.2 0
  checkNumber "rounded world cylinder cap contains its own top" (Just 0)
    (segmentHit cap cap cylinder)

queryLaws :: IO ()
queryLaws = forM_ samples $ \(surface, interior, _) -> do
  let original = partAt identity surface
  checkNumber "point segment inside" (Just 0) (segmentHit interior interior original)
  let outside = V3 40 1 40
  checkNumber "point segment outside" Nothing (segmentHit outside outside original)
  forM_ placements $ \placement -> do
    let placed = partAt placement surface
        move = at placement
        Bounds (V3 _ bottom _) (V3 _ top _) = bounds placed
        above = top + 2
        below = bottom - 2
    forM_ [(x, z) | x <- grid, z <- grid] $ \(localX, localZ) -> do
      let V3 x _ z = move (V3 localX 0 localZ)
          expected = (\y -> (above - y) / (above - below)) <$> topAt placed x z
      checkNumber "vertical contact agrees with height query" expected
        (segmentHit (V3 x above z) (V3 x below z) placed)
    forM_ [V3 4 7 5, V3 (-5) 1.1 0.7, V3 0.4 (-2) 1.1] $ \start -> do
      checkNumber "first contact is invariant under rigid placement"
        (segmentHit start interior original)
        (segmentHit (move start) (move interior) placed)
 where
  grid = [-2.61, -1.34, -0.67, 0, 0.7, 1.43, 2.7]

meshLaws :: IO ()
meshLaws = forM_ samples $ \(surface, interior, faceCount) ->
  forM_ placements $ \placement -> do
    let part = partAt placement surface
        mesh = triangles 8 part
        reference = at placement interior
        encloses (V3 x y z) =
          let Bounds (V3 lx ly lz) (V3 hx hy hz) = bounds part
          in inRange lx hx x && inRange ly hy y && inRange lz hz z
        directed = Map.fromListWith (+)
          [ ((u, v), 1 :: Int)
          | (a, b, c) <- mesh
          , (u, v) <- [(a, b), (b, c), (c, a)]
          ]
    check ("mesh has expected face count for " ++ show surface) (length mesh == faceCount)
    forM_ mesh $ \(a, b, c) -> do
      let outward = crossProduct (minus b a) (minus c a)
      check "non-degenerate outward-wound face" (dotProduct outward (minus a reference) > 0)
      check "all mesh vertices within geometric bounds" (all encloses [a, b, c])
    check "each directed edge has one reverse edge"
      (all (paired directed) (Map.toList directed))
    check "detail clamps at minimum" (triangles minBound part == triangles 3 part)
    check "detail clamps at maximum" (triangles maxBound part == triangles 64 part)
 where
  inRange lo hi value = value >= lo - 1e-11 && value <= hi + 1e-11
  paired directed ((u, v), count) = count == 1 && Map.lookup (v, u) directed == Just 1

samples :: [(Shape, V3, Int)]
samples =
  [ (Block size, V3 0 1 0, 12)
  , (Cylinder 2 3, V3 0 1 0, 32)
  , (Ball 2, V3 0 2 0, 48)
  , (Ramp size, V3 0 0.75 0, 8)
  , (Roof size, V3 0 0.75 0, 8)
  ]
 where
  size = V3 4 3 6

placements :: [Pose]
placements =
  [ identity
  , Pose (V3 11 (-3) 5) 0.37
  , Pose (V3 (-12) 7 0.5) (-2.3)
  ]

partAt :: Pose -> Shape -> Part
partAt placement surface = Part "geometry" "geometry" placement surface "#8899aa" Solid []

crossProduct :: V3 -> V3 -> V3
crossProduct (V3 x y z) (V3 a b c) = V3 (y * c - z * b) (z * a - x * c) (x * b - y * a)

dotProduct :: V3 -> V3 -> Double
dotProduct (V3 x y z) (V3 a b c) = x * a + y * b + z * c

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

checkPoint :: String -> V3 -> V3 -> IO ()
checkPoint label (V3 x y z) (V3 a b c) = do
  checkNumber (label ++ " X") (Just x) (Just a)
  checkNumber (label ++ " Y") (Just y) (Just b)
  checkNumber (label ++ " Z") (Just z) (Just c)

checkNumber :: String -> Maybe Double -> Maybe Double -> IO ()
checkNumber label expected actual =
  check (label ++ ", expected " ++ show expected ++ ", got " ++ show actual) agrees
 where
  agrees = case (expected, actual) of
    (Just a, Just b) -> abs (a - b) <= 1e-11 * max 1 (abs a)
    (Nothing, Nothing) -> True
    _ -> False
