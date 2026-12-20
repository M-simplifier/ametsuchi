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
import Control.Monad (foldM, guard)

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
        height <$ pointChord radius horizontal
      Ball radius ->
        (radius +) <$> pointChord radius horizontal
      Ramp size@(V3 _ height depth) ->
        (\localZ -> height * rampRise depth localZ) <$> footprint size
      Roof size@(V3 _ height depth) ->
        (\localZ -> height * gableRise depth (-abs localZ)) <$> footprint size
 where
  placement@(Pose (V3 baseX baseY baseZ) _) = pose part
  horizontal = V3 (x - baseX) 0 (z - baseZ)
  footprint size@(V3 width _ depth) =
    let V3 localX _ localZ = localBoxPoint placement size (V3 x baseY z)
    in localZ <$ guard (abs localX <= width / 2 && abs localZ <= depth / 2)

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
      Block size -> rectangular size []
      Cylinder radius height -> do
        vertical <- clipRange baseY (baseY + height) startY endY unitInterval
        roundPart <- clipRound radius (V3 startX 0 startZ) (V3 endX 0 endZ)
        intersect vertical roundPart
      Ball radius ->
        let centre = V3 0 radius 0
        in clipRound radius (minus fromBase centre) (minus toBase centre)
      Ramp size@(V3 _ _ depth) ->
        rectangular size [rampRise depth]
      Roof size@(V3 _ _ depth) ->
        rectangular size [gableRise depth, gableRise depth . negate]
 where
  placement@(Pose base@(V3 _ baseY _) _) = pose part
  V3 _ startY _ = start
  V3 _ endY _ = end
  fromBase@(V3 startX _ startZ) = minus start base
  toBase@(V3 endX _ endZ) = minus end base
  rectangular size@(V3 _ height _) slopes = do
    let localStart = localBoxPoint placement size start
        localEnd = localBoxPoint placement size end
        clipSlope interval rise =
          let above worldY (V3 _ _ z) = worldY - (baseY + height * rise z)
          in clipHalfSpace (above startY localStart) (above endY localEnd) interval
    interval <- clipBlock size localStart localEnd
    foldM clipSlope interval slopes

-- Placing and unplacing a point can move a closed edge by a few ulps,
-- especially when the part is small relative to its world position.
localBoxPoint :: Pose -> V3 -> V3 -> V3
localBoxPoint placement (V3 width height depth) point@(V3 worldX worldY worldZ) =
  V3 (snapRange (-width / 2) (width / 2) xTolerance x)
     (snapRange 0 height (translationError baseY worldY) y)
     (snapRange (-depth / 2) (depth / 2) zTolerance z)
 where
  Pose (V3 baseX baseY baseZ) angle = placement
  V3 x y z = unplace placement point
  (xTolerance, zTolerance)
    | angle == 0 = (translationError baseX worldX, translationError baseZ worldZ)
    | otherwise =
        (cosine * xError + sine * zError, sine * xError + cosine * zError)
  xError = coordinateError baseX worldX
  zError = coordinateError baseZ worldZ
  cosine = abs (cos angle)
  sine = abs (sin angle)
  translationError base world
    | base == 0 = 0
    | otherwise = coordinateError base world
  coordinateError base world = encodeFloat 1 (-49) * max (abs base) (abs world)

snapRange :: Double -> Double -> Double -> Double -> Double
snapRange lo hi tolerance x
  | x < lo && lo - x <= tolerance = lo
  | x > hi && x - hi <= tolerance = hi
  | otherwise = x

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
  | not (finitePoint start && finitePoint end) = Nothing
  | largestStep == 0 = unitInterval <$ pointChord radius start
  | not (finite perpendicular && finite centreAlong) = nearContact
  | abs (perpendicular - radius) <= uncertainty = nearContact
  | otherwise = do
      halfLength <- halfChord radius perpendicular
      let first = fraction (centreAlong - halfLength)
          final = fraction (centreAlong + halfLength)
      if nearEndpoint first || nearEndpoint final
        then nearContact
        else intersect unitInterval (Interval first final)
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
  perpendicular = magnitude (cross start scaledStep) / scaledLength
  centreAlong = -dot start scaledStep / scaledLength
  fraction distance = scaleFloat (negate (directionPower + extraPower)) distance / scaledLength
  uncertainty = roundoffAt (max radius (maxComponent start))
  timeUncertainty = max (roundoffAt 1) (fraction uncertainty)
  nearEndpoint t = abs t <= timeUncertainty || abs (t - 1) <= timeUncertainty
  nearContact = clipRoundExact radius start end

-- Re-evaluate ambiguous radial contacts with the exact values of the local
-- coordinates. The root formula keeps the small root stable near an endpoint.
clipRoundExact :: Double -> V3 -> V3 -> Maybe Interval
clipRoundExact radius start end = do
  guard (discriminant >= 0)
  guard (startTerm <= 0 || endTerm <= 0 || (projection <= 0 && projection + lengthSquared >= 0))
  let first = min 1 (entryFrom projection startTerm)
      final = max first (1 - entryFrom (-projection - lengthSquared) endTerm)
  pure (Interval first final)
 where
  (x, y, z) = rationalCoordinates start
  (u, v, w) = rationalCoordinates end
  dx = u - x
  dy = v - y
  dz = w - z
  lengthSquared = square dx + square dy + square dz
  radiusSquared = square (toRational radius)
  projection = x * dx + y * dy + z * dz
  startTerm = square x + square y + square z - radiusSquared
  endTerm = square u + square v + square w - radiusSquared
  discriminant = square projection - lengthSquared * startTerm
  entryFrom linear constant
    | constant <= 0 = 0
    | otherwise =
        fromRational (constant / (-linear))
          / (1 + sqrt (fromRational (discriminant / square linear)))

pointChord :: Double -> V3 -> Maybe Double
pointChord radius offset
  | not (finitePoint offset) = Nothing
  | abs (distance - radius) <= roundoffAt radius = do
      let (x, y, z) = rationalCoordinates offset
          radiusSquared = square (toRational radius)
          remaining = radiusSquared - square x - square y - square z
      guard (remaining >= 0)
      pure (radius * sqrt (fromRational (remaining / radiusSquared)))
  | otherwise = halfChord radius distance
 where
  distance = magnitude offset

-- A few rounding errors can compound in a projection and a length. Values
-- within this window take the exact predicate path.
roundoffAt :: Double -> Double
roundoffAt x = encodeFloat 1 (-47) * x

rationalCoordinates :: V3 -> (Rational, Rational, Rational)
rationalCoordinates (V3 x y z) = (toRational x, toRational y, toRational z)

square :: Num a => a -> a
square x = x * x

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
