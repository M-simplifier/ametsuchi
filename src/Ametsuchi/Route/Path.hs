-- | Distance along a centerline and a moving frame for roads, rails and scenery.
module Ametsuchi.Route.Path
  ( PathTopology (..)
  , Path
  , PathError (..)
  , polyline
  , spline
  , pathLength
  , PathFrame
  , samplePath
  , frameDistance
  , framePosition
  , frameForward
  , frameRight
  , frameUp
  , PathOffset (..)
  , pointAtOffset
  ) where

import Ametsuchi.Types (V3 (..), minus, plus, scale)
import Control.Monad (foldM, unless)
import Data.Array (Array, (!), bounds, listArray)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)

data PathTopology = OpenPath | ClosedPath deriving (Eq, Show)

data PathError
  = TooFewWaypoints !PathTopology
  | NonFiniteWaypoint !Int
  | CoincidentWaypoints !Int   -- ^ The segment starting at this waypoint has zero length.
  | InvalidSplineResolution !Int
  | UndefinedSplineTangent !Int
  | UnmeasurableSegment !Int  -- ^ A local or cumulative length could not be represented.
  deriving (Eq, Show)

data Curve = Curve !V3 !V3 !V3 !Interpolation deriving (Eq, Show)
data Interpolation = Linear | Hermite !V3 !V3 deriving (Eq, Show)
data Edge = Edge !V3 !V3 !V3 !Double  -- Endpoints, direction and centripetal knot interval.
data Basis = Basis !V3 !V3 deriving (Eq, Show)  -- Forward and right.

data Section = Section
  { sectionCurve :: !Curve
  , parameterFrom :: !Double
  , parameterTo :: !Double
  , distanceFrom :: !Double
  , distanceTo :: !Double
  , basisFrom :: !Basis
  , basisTo :: !Basis
  } deriving (Eq, Show)

data Path = Path !PathTopology !Double !Double !(Array Int Section) deriving (Eq, Show)

-- | Open paths require at least two waypoints and closed paths require at
-- least three. A closed path joins the last waypoint back to the first.
-- The first waypoint may be repeated once at the end.
polyline :: PathTopology -> [V3] -> Either PathError Path
polyline topology points = do
  edges <- makeEdges topology points
  buildPath topology 1 (fmap (\(Edge from to _ _) -> Curve from to (minus to from) Linear) edges)

-- | A centripetal Catmull-Rom spline through the waypoints. The resolution is
-- the positive number of length samples per waypoint span. Higher values
-- refine the arc-length approximation while leaving the curve itself fixed.
spline :: PathTopology -> Int -> [V3] -> Either PathError Path
spline topology resolution points
  | resolution <= 0 = Left (InvalidSplineResolution resolution)
  | otherwise = do
      edges <- makeEdges topology points
      let (firstNeighbor, lastNeighbor) = case topology of
            OpenPath -> (Nothing, Nothing)
            ClosedPath -> (Just (NE.last edges), Just (NE.head edges))
          previous = firstNeighbor :| map Just (NE.toList edges)
          following = foldr (NE.cons . Just) (lastNeighbor :| []) (NE.tail edges)
          neighbors = NE.zip previous (NE.zip edges following)
      curves <- sequenceA (NE.zipWith makeCurve (0 :| [1 ..]) neighbors)
      buildPath topology resolution curves

makeEdges :: PathTopology -> [V3] -> Either PathError (NonEmpty Edge)
makeEdges topology rawPoints = do
  traverse_ (\(index, point) -> unless (finitePoint point) (Left (NonFiniteWaypoint index)))
    (zip [0 ..] rawPoints)
  case points of
    first : second : rest -> case topology of
      OpenPath -> buildEdges first (second :| rest)
      ClosedPath -> case rest of
        [] -> Left (TooFewWaypoints topology)
        _ -> buildEdges first (second :| (rest ++ [first]))
    _ -> Left (TooFewWaypoints topology)
  where
    points = case (topology, rawPoints) of
      (ClosedPath, first : rest) -> case reverse rest of
        final : middle | final == first -> first : reverse middle
        _ -> rawPoints
      _ -> rawPoints
    buildEdges first endpoints =
      traverse makeEdge (NE.zip (0 :| [1 ..]) (NE.zip (first :| NE.toList endpoints) endpoints))
    makeEdge (index, (from, to))
      | from == to = Left (CoincidentWaypoints index)
      | otherwise = case unit chord of
          Just direction | finite length' -> Right (Edge from to direction (sqrt length'))
          _ -> Left (UnmeasurableSegment index)
      where
        chord = minus to from
        length' = magnitude chord

makeCurve :: Int -> (Maybe Edge, (Edge, Maybe Edge)) -> Either PathError Curve
makeCurve index (previous, (edge@(Edge from to _ knot), next)) = do
  unless (usable start) (Left (UndefinedSplineTangent index))
  unless (usable end) (Left (UndefinedSplineTangent (index + 1)))
  pure (Curve from to chord (Hermite start end))
  where
    chord = minus to from
    start = maybe chord (\before -> scale knot (slope before edge)) previous
    end = maybe chord (\after -> scale knot (slope edge after)) next
    usable value = finitePoint value && value /= V3 0 0 0
    slope (Edge _ _ incoming dt0) (Edge _ _ outgoing dt1) =
      scale (dt0 * (dt1 / (dt0 + dt1))) (incoming `plus` outgoing)

data Measurement = Measurement !Double ![Section]

buildPath :: PathTopology -> Int -> NonEmpty Curve -> Either PathError Path
buildPath topology resolution curves = do
  Measurement length' measured <- foldM (measureCurve resolution) (Measurement 0 [])
    (NE.zip (0 :| [1 ..]) curves)
  case NE.nonEmpty measured of
    Nothing -> Left (TooFewWaypoints topology)
    Just backwards ->
      let forwards = NE.reverse backwards
          roll = case topology of
            OpenPath -> 0
            ClosedPath -> closingRoll (basisFrom (NE.head forwards)) (basisTo (NE.head backwards))
          sections = listArray (0, NE.length forwards - 1) (NE.toList forwards)
      in Right (Path topology length' roll sections)

measureCurve :: Int -> Measurement -> (Int, Curve) -> Either PathError Measurement
measureCurve resolution initial (index, curve) = go initial 1 0 (V3 0 0 0)
  where
    go (Measurement distance measured) step startT startOffset = do
      let endT = fromIntegral step / fromIntegral resolution
          endOffset = offsetOn curve endT
          chord = minus endOffset startOffset
          endDistance = distance + magnitude chord
      unless (finite endDistance && endDistance > distance && finitePoint (placeOffset curve endT endOffset))
        (Left (UnmeasurableSegment index))
      case unit chord of
        Nothing -> Left (UnmeasurableSegment index)
        Just chordDirection ->
          let startForward = fromMaybe chordDirection (unit (derivative curve startT))
              endForward = fromMaybe chordDirection (unit (derivative curve endT))
              startBasis = case measured of
                [] -> Basis startForward (initialRight startForward)
                previous : _ -> transport (basisTo previous) startForward
              endBasis = transport startBasis endForward
              section = Section curve startT endT distance endDistance startBasis endBasis
              result = Measurement endDistance (section : measured)
          in if step == resolution then Right result else go result (step + 1) endT endOffset

-- Measure spans relative to their start, so large scene origins do not
-- introduce spurious length from rounding absolute sample positions.
offsetOn :: Curve -> Double -> V3
offsetOn (Curve _ _ delta Linear) t = scale t delta
offsetOn (Curve _ _ delta (Hermite m0 m1)) t =
  scale (t * t * (3 - 2 * t)) delta
    `plus` scale (t * (1 - t) * (1 - t)) m0
    `plus` scale (t * t * (t - 1)) m1

placeOffset :: Curve -> Double -> V3 -> V3
placeOffset (Curve start end _ _) t displacement
  | t == 1 = end
  | otherwise = plus start displacement

derivative :: Curve -> Double -> V3
derivative (Curve _ _ delta Linear) _ = delta
derivative (Curve _ _ delta (Hermite m0 m1)) t =
  scale (6 * t * (1 - t)) delta
    `plus` scale ((1 - t) * (1 - 3 * t)) m0
    `plus` scale (t * (3 * t - 2)) m1

pathLength :: Path -> Double
pathLength (Path _ length' _ _) = length'

data PathFrame = PathFrame !Double !V3 !Basis deriving (Eq, Show)

-- | Sample at distance in metres. Open paths clamp to their ends and closed
-- paths wrap in either direction. A polyline uses the outgoing frame exactly
-- at a corner. A nonfinite station or resulting position gives 'Nothing'.
samplePath :: Path -> Double -> Maybe PathFrame
samplePath (Path topology length' roll sections) requested
  | finite requested && finitePoint point = Just (PathFrame distance point (Basis forward right))
  | otherwise = Nothing
  where
    distance = case topology of
      OpenPath -> max 0 (min length' requested)
      ClosedPath -> wrapDistance length' requested
    section = findSection sections distance
    fraction = (distance - distanceFrom section) / (distanceTo section - distanceFrom section)
    parameter = (1 - fraction) * parameterFrom section + fraction * parameterTo section
    curve = sectionCurve section
    point = placeOffset curve parameter (offsetOn curve parameter)
    start@(Basis startForward _) = basisFrom section
    forward = fromMaybe startForward (unit (derivative curve parameter))
    Basis _ initial = transport start forward
    angle = roll * (distance / length')
    right = scale (cos angle) initial `plus` scale (sin angle) (cross forward initial)

findSection :: Array Int Section -> Double -> Section
findSection sections distance = uncurry narrow (bounds sections)
  where
    narrow low high
      | low == high = sections ! low
      | distance < distanceTo (sections ! middle) = narrow low middle
      | otherwise = narrow (middle + 1) high
      where middle = low + (high - low) `div` 2

wrapDistance :: Double -> Double -> Double
wrapDistance period requested
  | requested >= 0 && requested < period = requested
  | remainder >= period = 0
  | otherwise = remainder
  where
    lap = toRational period
    distance = toRational requested
    laps = floor (distance / lap) :: Integer
    remainder = fromRational (distance - fromInteger laps * lap)

frameDistance :: PathFrame -> Double
frameDistance (PathFrame distance _ _) = distance

framePosition, frameForward, frameRight, frameUp :: PathFrame -> V3
framePosition (PathFrame _ point _) = point
frameForward (PathFrame _ _ (Basis forward _)) = forward
frameRight (PathFrame _ _ (Basis _ right)) = right
frameUp frame = cross (frameForward frame) (frameRight frame)

data PathOffset = PathOffset
  { lateralOffset :: !Double
  , elevationOffset :: !Double
  } deriving (Eq, Show)

-- | Offsets are in the sampled frame. Positive lateral is to the right
-- when facing forward. Elevation follows the frame's up axis on a slope.
pointAtOffset :: PathFrame -> PathOffset -> V3
pointAtOffset frame (PathOffset lateral elevation) = framePosition frame
  `plus` scale lateral (frameRight frame)
  `plus` scale elevation (frameUp frame)

initialRight :: V3 -> V3
initialRight forward = fromMaybe (V3 1 0 0) (unit (cross (V3 0 1 0) forward))

-- Parallel transport the right vector by the shortest rotation between tangents.
transport :: Basis -> V3 -> Basis
transport (Basis from right) to = Basis to perpendicular
  where
    axis = cross from to
    sine = magnitude axis
    cosine = max (-1) (min 1 (dot from to))
    turned
      -- At a reversal the right vector itself is the half-turn axis.
      | sine < 1e-12 = right
      | otherwise =
          let normal = divide axis sine
          in scale cosine right `plus` scale sine (cross normal right)
               `plus` scale ((1 - cosine) * dot normal right) normal
    perpendicular = fromMaybe (initialRight to) (unit (turned `minus` scale (dot to turned) to))

closingRoll :: Basis -> Basis -> Double
closingRoll (Basis forward firstRight) lastBasis =
  atan2 (dot forward (cross lastRight firstRight)) (dot lastRight firstRight)
  where Basis _ lastRight = transport lastBasis forward

dot :: V3 -> V3 -> Double
dot (V3 x y z) (V3 a b c) = x * a + y * b + z * c

cross :: V3 -> V3 -> V3
cross (V3 x y z) (V3 a b c) = V3 (y * c - z * b) (z * a - x * c) (x * b - y * a)

divide :: V3 -> Double -> V3
divide (V3 x y z) divisor = V3 (x / divisor) (y / divisor) (z / divisor)

largest :: V3 -> Double
largest (V3 x y z) = max (abs x) (max (abs y) (abs z))

magnitude :: V3 -> Double
magnitude value
  | biggest == 0 = 0
  | otherwise = biggest * sqrt (dot scaled scaled)
  where
    biggest = largest value
    scaled = divide value biggest

unit :: V3 -> Maybe V3
unit value
  | biggest > 0 && finite lengthSquared && lengthSquared > 0 =
      Just (divide scaled (sqrt lengthSquared))
  | otherwise = Nothing
  where
    biggest = largest value
    scaled = divide value biggest
    lengthSquared = dot scaled scaled

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

finitePoint :: V3 -> Bool
finitePoint (V3 x y z) = all finite [x, y, z]
