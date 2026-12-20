-- | Space queries and outward-wound meshes for the five primitive shapes.
-- Queries use the analytic shapes in world space. Dimensions must be positive
-- and finite, and poses and query coordinates must be finite.
module Ametsuchi.Geometry
  ( bounds
  , topAt
  , segmentHit
  , triangles
  ) where

import Ametsuchi.Types
  ( Bounds (Bounds)
  , Part (pose, shape)
  , Pose (Pose)
  , Shape (..)
  , V3 (..)
  , at
  , minus
  , unplace
  )
import Control.Monad (guard)

-- | Tight world-space axis-aligned bounds, including the entire base.
bounds :: Part -> Bounds
bounds part = case shape part of
  Block size -> rectangular size
  Cylinder radius height -> box radius height radius
  Ball radius -> box radius (2 * radius) radius
  Ramp size -> rectangular size
  Roof size -> rectangular size
 where
  Pose (V3 x y z) angle = pose part
  cosine = abs (cos angle)
  sine = abs (sin angle)
  rectangular (V3 width height depth) =
    box (cosine * halfWidth + sine * halfDepth) height
        (sine * halfWidth + cosine * halfDepth)
   where
    halfWidth = width / 2
    halfDepth = depth / 2
  box halfWidth height halfDepth =
    Bounds (V3 (x - halfWidth) y (z - halfDepth))
           (V3 (x + halfWidth) (y + height) (z + halfDepth))

-- | Highest world Y in the solid at world X and Z, including the footprint rim.
topAt :: Part -> Double -> Double -> Maybe Double
topAt part x z
  | not (finite x && finite z) = Nothing
  | otherwise = (+ baseY) <$> case shape part of
      Block size@(V3 _ height _) ->
        height <$ footprint size
      Cylinder radius height ->
        height <$ guard (distance <= radius)
      Ball radius ->
        (radius +) <$> halfChord radius distance
      Ramp size@(V3 _ height depth) ->
        (height * rampRise depth localZ) <$ footprint size
      Roof size@(V3 _ height depth) ->
        (height * gableRise depth (-abs localZ)) <$ footprint size
 where
  placement@(Pose (V3 baseX baseY baseZ) _) = pose part
  V3 localX _ localZ = unplace placement (V3 x baseY z)
  distance = magnitude (V3 (x - baseX) 0 (z - baseZ))
  footprint (V3 width _ depth) =
    guard (abs localX <= width / 2 && abs localZ <= depth / 2)

rampRise :: Double -> Double -> Double
rampRise depth z = 0.5 + z / depth

gableRise :: Double -> Double -> Double
gableRise depth z = 1 + z / (depth / 2)

-- | First contact of the closed segment, parameterized from 0 at the first
-- endpoint to 1 at the second. A segment beginning in the solid returns 0.
segmentHit :: V3 -> V3 -> Part -> Maybe Double
segmentHit start end part
  | not (finitePoint start && finitePoint end) = Nothing
  | otherwise = entry <$> case shape part of
      Block size -> clipBlock size localStart localEnd
      Cylinder radius height -> do
        vertical <- clipRange 0 height startY endY unitInterval
        roundPart <- clipRound radius (V3 startX 0 startZ) (V3 endX 0 endZ)
        intersect vertical roundPart
      Ball radius ->
        let centre = V3 0 radius 0
        in clipRound radius (minus fromBase centre) (minus toBase centre)
      Ramp size@(V3 _ height depth) -> do
        interval <- clipBlock size localStart localEnd
        clipSlope height (rampRise depth) interval
      Roof size@(V3 _ height depth) -> do
        interval <- clipBlock size localStart localEnd
        belowLeftFace <- clipSlope height (gableRise depth) interval
        clipSlope height (gableRise depth . negate) belowLeftFace
 where
  placement@(Pose base _) = pose part
  fromBase@(V3 startX startY startZ) = minus start base
  toBase@(V3 endX endY endZ) = minus end base
  localStart = unplace placement start
  localEnd = unplace placement end
  clipSlope height rise =
    let above (V3 _ y z) = y / height - rise z
    in clipHalfSpace (above localStart) (above localEnd)

data Interval = Interval { entry :: !Double, exit :: !Double }

unitInterval :: Interval
unitInterval = Interval 0 1

intersect :: Interval -> Interval -> Maybe Interval
intersect a b
  | first <= final = Just (Interval first final)
  | otherwise = Nothing
 where
  first = max (entry a) (entry b)
  final = min (exit a) (exit b)

clipBlock :: V3 -> V3 -> V3 -> Maybe Interval
clipBlock (V3 width height depth) (V3 ax ay az) (V3 bx by bz) = do
  inWidth <- clipRange (-width / 2) (width / 2) ax bx unitInterval
  inHeight <- clipRange 0 height ay by inWidth
  clipRange (-depth / 2) (depth / 2) az bz inHeight

clipRange :: Double -> Double -> Double -> Double -> Interval -> Maybe Interval
clipRange lo hi start end interval =
  clipHalfSpace (lo - start) (lo - end) interval
    >>= clipHalfSpace (start - hi) (end - hi)

-- The signed distance is linear along the segment. Zero is inside.
clipHalfSpace :: Double -> Double -> Interval -> Maybe Interval
clipHalfSpace start end interval
  | start <= 0 && end <= 0 = Just interval
  | start > 0 && end > 0 = Nothing
  | start <= 0 = intersect interval (Interval 0 crossing)
  | otherwise = intersect interval (Interval crossing 1)
 where
  difference = start - end
  crossing
    | isInfinite difference = (start / 2) / (start / 2 - end / 2)
    | otherwise = start / difference

-- Project the centre onto the line and intersect it with the resulting chord.
-- This avoids subtracting the squared longitudinal distance in a quadratic
-- discriminant, which can erase a small chord on a long segment.
clipRound :: Double -> V3 -> V3 -> Maybe Interval
clipRound radius start end
  | largestStep == 0 = unitInterval <$ guard (magnitude start <= radius)
  | otherwise = do
      halfLength <- halfChord radius (magnitude (cross start scaledStep) / scaledLength)
      intersect unitInterval
        (Interval (fraction (centreAlong - halfLength))
                  (fraction (centreAlong + halfLength)))
 where
  rawStep = minus end start
  -- Scale by a power of two so that normalization preserves direction ratios.
  (step, extraPower)
    | isInfinite (maxComponent rawStep) = (minus (rescale (-1) end) (rescale (-1) start), 1)
    | otherwise = (rawStep, 0)
  largestStep = maxComponent step
  directionPower = exponent largestStep
  scaledStep = rescale (-directionPower) step
  scaledLength = sqrt (dot scaledStep scaledStep)
  centreAlong = -dot start scaledStep / scaledLength
  fraction distance = scaleFloat (negate (directionPower + extraPower)) distance / scaledLength

rescale :: Int -> V3 -> V3
rescale power (V3 x y z) = V3 (scaleFloat power x) (scaleFloat power y) (scaleFloat power z)

halfChord :: Double -> Double -> Maybe Double
halfChord radius distance
  | distance <= radius =
      Just (radius * sqrt (((radius - distance) / radius) * (1 + distance / radius)))
  | otherwise = Nothing

maxComponent :: V3 -> Double
maxComponent (V3 x y z) = max (abs x) (max (abs y) (abs z))

divide :: V3 -> Double -> V3
divide (V3 x y z) d = V3 (x / d) (y / d) (z / d)

magnitude :: V3 -> Double
magnitude vector
  | largest == 0 || isInfinite largest = largest
  | otherwise = largest * sqrt (dot scaled scaled)
 where
  largest = maxComponent vector
  scaled = divide vector largest

dot :: V3 -> V3 -> Double
dot (V3 x y z) (V3 a b c) = x * a + y * b + z * c

cross :: V3 -> V3 -> V3
cross (V3 x y z) (V3 a b c) = V3 (y * c - z * b) (z * a - x * c) (x * b - y * a)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

finitePoint :: V3 -> Bool
finitePoint (V3 x y z) = finite x && finite y && finite z

type Triangle = (V3, V3, V3)

-- | Closed outward-wound triangle mesh in world space. Circular rings have
-- between 3 and 64 sides. A ball has half as many latitude bands, rounded up.
triangles :: Int -> Part -> [(V3, V3, V3)]
triangles detail part = map transform (localTriangles sides (shape part))
 where
  sides = max 3 (min 64 detail)
  place = at (pose part)
  transform (a, b, c) = (place a, place b, place c)

localTriangles :: Int -> Shape -> [Triangle]
localTriangles _ (Block size@(V3 _ height _)) = concat
  [ quad a b c d
  , quad e h g f
  , quad a e f b
  , quad b f g c
  , quad c g h d
  , quad d h e a
  ]
 where
  (a, b, c, d) = rectangle size 0
  (e, f, g, h) = rectangle size height
localTriangles _ (Ramp size@(V3 _ height _)) =
  quad a b c d ++ quad c g h d ++ quad a h g b ++ [(b, g, c), (d, h, a)]
 where
  (a, b, c, d) = rectangle size 0
  (_, _, g, h) = rectangle size height
localTriangles _ (Roof size@(V3 width height _)) =
  quad a b c d ++ quad a e f b ++ quad c f e d ++ [(b, f, c), (d, e, a)]
 where
  (a, b, c, d) = rectangle size 0
  e = V3 (-width / 2) height 0
  f = V3 (width / 2) height 0
localTriangles sides (Cylinder radius height) =
  joinSlices [Tip (V3 0 0 0), ring 0, ring height, Tip (V3 0 height 0)]
 where
  ring = circle sides radius
localTriangles sides (Ball radius) =
  joinSlices (Tip (V3 0 0 0) : rings ++ [Tip (V3 0 (2 * radius) 0)])
 where
  steps = max 2 ((sides + 1) `div` 2)
  rings =
    [ circle sides (radius * sin angle) (radius * (1 - cos angle))
    | band <- [1 .. steps - 1]
    , let angle = pi * fromIntegral band / fromIntegral steps
    ]

rectangle :: V3 -> Double -> (V3, V3, V3, V3)
rectangle (V3 width _ depth) height =
  ( V3 (-halfWidth) height (-halfDepth)
  , V3 halfWidth height (-halfDepth)
  , V3 halfWidth height halfDepth
  , V3 (-halfWidth) height halfDepth
  )
 where
  halfWidth = width / 2
  halfDepth = depth / 2

quad :: V3 -> V3 -> V3 -> V3 -> [Triangle]
quad a b c d = [(a, b, c), (a, c, d)]

data Slice = Tip !V3 | Ring [V3]

circle :: Int -> Double -> Double -> Slice
circle sides radius height = Ring
  [ V3 (radius * cos angle) height (radius * sin angle)
  | side <- [0 .. sides - 1]
  , let angle = 2 * pi * fromIntegral side / fromIntegral sides
  ]

joinSlices :: [Slice] -> [Triangle]
joinSlices slices = concat (zipWith join slices (drop 1 slices))
 where
  join (Tip point) (Ring ring) = [(point, a, b) | (a, b) <- edges ring]
  join (Ring ring) (Tip point) = [(point, b, a) | (a, b) <- edges ring]
  join (Ring low) (Ring high) =
    concat (zipWith side (edges low) (edges high))
  join (Tip _) (Tip _) = []
  side (a, b) (c, d) = quad a c d b
  edges [] = []
  edges points@(first : rest) = zip points (rest ++ [first])
