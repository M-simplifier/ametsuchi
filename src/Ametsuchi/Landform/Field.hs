module Ametsuchi.Landform.Field
  ( Field
  , implicitField, sampleField, inside
  , sphere, box, capsule, tunnel, heightField
  , placeField, union, intersection, difference
  , smoothUnion, smoothIntersection, smoothDifference
  , normalAt, finite, finitePoint, unitVector
  ) where

import Ametsuchi.Types (Bounds (..), Pose, V3 (..), minus, scale, unplace)
import Data.Foldable qualified as Foldable
import Data.List.NonEmpty (NonEmpty (..))

-- | A continuous scalar field in metres. Negative is solid, positive is air.
-- Zero is the surface. A field need only preserve the sign convention and
-- need not return the exact Euclidean distance to the surface.
newtype Field = Field (V3 -> Double)

-- | Supply a continuous field with finite values wherever it will be sampled.
implicitField :: (V3 -> Double) -> Field
implicitField = Field

sampleField :: Field -> V3 -> Double
sampleField (Field f) = f

-- | Strict interior. A point on the zero surface is available as a contact.
inside :: Field -> V3 -> Bool
inside field point = sampleField field point < 0

-- | Sphere with a world-space centre and a positive radius.
sphere :: V3 -> Double -> Field
sphere centre radius = Field (\point -> magnitude (minus point centre) - radius)

-- | Axis-aligned box with finite, ordered bounds and positive side lengths.
box :: Bounds -> Field
box (Bounds (V3 lx ly lz) (V3 hx hy hz)) = Field distance
  where
    distance (V3 x y z) =
      let qx = max (lx - x) (x - hx)
          qy = max (ly - y) (y - hy)
          qz = max (lz - z) (z - hz)
          outside = V3 (max 0 qx) (max 0 qy) (max 0 qz)
      in magnitude outside + min 0 (max qx (max qy qz))

-- | A segment thickened by a positive radius. Coincident endpoints form a sphere.
capsule :: V3 -> V3 -> Double -> Field
capsule first second radius = case unitVector path of
  Nothing
    | finitePoint first && first == second -> sphere first radius
    | otherwise -> Field (const (0 / 0))
  Just direction -> Field (distance direction)
  where
    path = minus second first
    pathLength = magnitude path
    distance direction point
      | projection <= 0 = magnitude fromStart - radius
      | projection >= pathLength = magnitude (minus point second) - radius
      | otherwise = magnitude (minus fromStart (scale projection direction)) - radius
      where
        fromStart = minus point first
        projection = dot fromStart direction

-- | A constant-radius tunnel volume along a polyline. Carve it with
-- 'difference' or 'smoothDifference'. A single knot forms a chamber.
tunnel :: Double -> NonEmpty V3 -> Field
tunnel radius (first :| rest) = case rest of
  [] -> sphere first radius
  second : others -> Foldable.foldl' union (capsule first second radius)
    (zipWith (\a b -> capsule a b radius) rest others)

-- | Solid below @height x z@. The scalar is vertical clearance in metres.
heightField :: (Double -> Double -> Double) -> Field
heightField height = Field (\(V3 x y z) -> y - height x z)

-- | Move the field by a translation and right-handed Y-up yaw.
placeField :: Pose -> Field -> Field
placeField pose (Field f) = Field (f . unplace pose)

-- | Ordinary constructive solid geometry. In @difference rock cut@, the
-- interior of @cut@ becomes air.
union, intersection, difference :: Field -> Field -> Field
union (Field a) (Field b) = Field (\p -> min (a p) (b p))
intersection (Field a) (Field b) = Field (\p -> max (a p) (b p))
difference (Field a) (Field b) = Field (\p -> max (a p) (negate (b p)))

-- | Smooth constructive solid geometry. The finite blend width acts on the
-- field values. Nonpositive widths give the corresponding sharp operation.
smoothUnion, smoothIntersection, smoothDifference :: Double -> Field -> Field -> Field
smoothUnion width (Field a) (Field b) = Field (\p -> smoothMin width (a p) (b p))
smoothIntersection width (Field a) (Field b) =
  Field (\p -> negate (smoothMin width (negate (a p)) (negate (b p))))
smoothDifference width (Field a) (Field b) =
  Field (\p -> negate (smoothMin width (negate (a p)) (b p)))

smoothMin :: Double -> Double -> Double -> Double
smoothMin width a b
  | width <= 0 = min a b
  | otherwise = min a b - (0.25 * width) * overlap * overlap
  where
    overlap = max 0 (1 - abs (a - b) / width)

-- | Estimate the outward unit normal with a central difference step in
-- metres. Returns 'Nothing' for a flat field or an unresolved derivative.
normalAt :: Double -> Field -> V3 -> Maybe V3
normalAt step (Field f) (V3 x y z)
  | step <= 0 || not (finite step) = Nothing
  | otherwise = do
      dx <- derivative x (\t -> f (V3 t y z))
      dy <- derivative y (\t -> f (V3 x t z))
      dz <- derivative z (\t -> f (V3 x y t))
      unitVector (V3 dx dy dz)
  where
    derivative coordinate evaluate
      | not (finite below && finite above && below < coordinate && coordinate < above) =
          Nothing
      | otherwise =
          let change = evaluate above - evaluate below
              spanWidth = above - below
              slope = change / spanWidth
          in if finite slope && finite spanWidth then Just slope else Nothing
      where
        below = coordinate - step
        above = coordinate + step

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

finitePoint :: V3 -> Bool
finitePoint (V3 x y z) = finite x && finite y && finite z

dot :: V3 -> V3 -> Double
dot (V3 x y z) (V3 a b c) = x * a + y * b + z * c

largestComponent :: V3 -> Double
largestComponent (V3 x y z) = max (abs x) (max (abs y) (abs z))

divide :: V3 -> Double -> V3
divide (V3 x y z) d = V3 (x / d) (y / d) (z / d)

magnitude :: V3 -> Double
magnitude vector
  | largest == 0 || isInfinite largest = largest
  | otherwise = largest * sqrt (dot scaled scaled)
  where
    largest = largestComponent vector
    scaled = divide vector largest

unitVector :: V3 -> Maybe V3
unitVector vector
  | not (finitePoint vector) || largest == 0 = Nothing
  | otherwise = Just (divide scaled (sqrt (dot scaled scaled)))
  where
    largest = largestComponent vector
    scaled = divide vector largest
