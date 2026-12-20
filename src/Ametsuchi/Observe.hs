-- | Measure a world under an input, test a named condition, and search either
-- side of that pair. Visibility probes use the same parts as the scene.
module Ametsuchi.Observe
  ( Observation (..)
  , Check (..)
  , Verdict (..)
  , expect
  , expectBy
  , preserve
  , preserveBy
  , CheckRef (..)
  , CheckResult (..)
  , Witness (..)
  , evaluate
  , replay
  , SearchProgress (..)
  , SearchOutcome (..)
  , SearchReport (..)
  , searchWorlds
  , searchInputs
  , TimedEye (..)
  , SightTarget (..)
  , SightQuery (..)
  , defaultSight
  , SightError (..)
  , Occluder (..)
  , SightSample (..)
  , SampledWindow (..)
  , SightTrace (..)
  , validateTrajectory
  , sampleTrajectory
  , traceSight
  , sightCheck
  , findSightRoutes
  ) where

import qualified Ametsuchi.Geometry as Geometry
import qualified Ametsuchi.Spatial as Spatial
import Ametsuchi.Types (Bounds (..), Key, Part (..), Use (..), V3 (..), plus, scale)
import Control.Monad (unless)
import qualified Data.IntSet as IntSet
import qualified Data.List as List
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Numeric.Natural (Natural)

-- | A measurement and a reason to report when it is unavailable.
data Observation world input value = Observation
  { observationName :: !String
  , runObservation :: world -> input -> Either String value
  }

data Check world input = Check
  { checkName :: !String
  , runCheck :: world -> input -> Verdict
  }

data Verdict
  = Passed !String
  | Failed { expectedValue :: !String, observedValue :: !String }
  | Unknown !String
  deriving (Eq, Show)

-- | Require exact equality with a supplied target value.
expect :: (Eq value, Show value) => Observation world input value -> value -> Check world input
expect = expectBy (==)

-- | The comparison receives the reference value first and the measurement
-- second. A numerical tolerance can be relative to the same reference for
-- every candidate.
expectBy :: Show value
  => (value -> value -> Bool) -> Observation world input value -> value -> Check world input
expectBy agrees observation expected = Check (observationName observation) $ \world input ->
  case runObservation observation world input of
    Left reason -> Unknown reason
    Right actual
      | agrees expected actual -> Passed (show actual)
      | otherwise -> Failed (show expected) (show actual)

-- | Measure the reference pair once and use its value as the target.
preserve :: (Eq value, Show value)
  => Observation world input value -> world -> input -> Check world input
preserve = preserveBy (==)

preserveBy :: Show value
  => (value -> value -> Bool) -> Observation world input value -> world -> input -> Check world input
preserveBy agrees observation reference input =
  case runObservation observation reference input of
    Left reason -> Check (observationName observation) (\_ _ -> Unknown ("Reference unavailable. " ++ reason))
    Right expected -> expectBy agrees observation expected

-- | Position in the query, beginning at zero, and its author-supplied name.
data CheckRef = CheckRef
  { checkIndex :: !Int
  , checkLabel :: !String
  } deriving (Eq, Show)

data CheckResult = CheckResult
  { resultCheck :: !CheckRef
  , resultVerdict :: !Verdict
  } deriving (Eq, Show)

-- | The original candidate pair and the results in query order. Pass the
-- same checks back to 'replay' to rerun the observation.
data Witness world input = Witness
  { witnessWorld :: world
  , witnessInput :: input
  , witnessChecks :: [CheckResult]
  } deriving (Eq, Show)

evaluate :: [Check world input] -> world -> input -> Witness world input
evaluate checks world input = Witness world input (zipWith judge [0 ..] checks)
  where
    judge index check = CheckResult (CheckRef index (checkName check)) (runCheck check world input)

replay :: [Check world input] -> Witness world input -> Witness world input
replay checks witness = evaluate checks (witnessWorld witness) (witnessInput witness)

data SearchProgress = Exhaustive | BudgetReached deriving (Eq, Show)

-- | 'NoMatch' covers the entire supplied candidate space. An unfinished
-- search or an unresolved candidate can leave a search 'Undetermined'.
data SearchOutcome = MatchesFound | NoMatch | Undetermined deriving (Eq, Show)

data SearchReport world input = SearchReport
  { evaluatedCandidates :: !Natural
  , searchProgress :: !SearchProgress
  , searchOutcome :: !SearchOutcome
  , matches :: [Witness world input]
  , rejected :: [Witness world input]
  , unresolved :: [Witness world input]
  -- | For a nonempty exhausted space with no matches, a set of checks that
  -- rejects every candidate. Removing any check from this set leaves at
  -- least one candidate without a known rejection by the remaining checks.
  , conflictingChecks :: [CheckRef]
  } deriving (Eq, Show)

-- | Test candidate worlds in order under one fixed input. The budget caps
-- candidate evaluations, and each result group keeps the supplied order.
searchWorlds :: Natural -> [Check world input] -> input -> [world] -> SearchReport world input
searchWorlds budget checks input = search budget (\world -> evaluate checks world input)

-- | Try candidate inputs against one fixed world under the same search rules.
searchInputs :: Natural -> [Check world input] -> world -> [input] -> SearchReport world input
searchInputs budget checks world = search budget (evaluate checks world)

search :: Natural -> (candidate -> Witness world input) -> [candidate] -> SearchReport world input
search budget checkCandidate = visit budget 0 [] [] []
  where
    visit !remaining !count good bad pending candidates = case candidates of
      [] -> report Exhaustive count good bad pending
      _ | remaining == 0 -> report BudgetReached count good bad pending
      candidate : rest ->
        let witness = checkCandidate candidate
            verdicts = map resultVerdict (witnessChecks witness)
            advance = visit (remaining - 1) (count + 1)
        in if any isFailure verdicts
            then advance good (witness : bad) pending rest
            else if any isUnknown verdicts
              then advance good bad (witness : pending) rest
              else advance (witness : good) bad pending rest
    report progress count good bad pending = SearchReport
      { evaluatedCandidates = count
      , searchProgress = progress
      , searchOutcome = outcome
      , matches = reverse good
      , rejected = reverse bad
      , unresolved = reverse pending
      , conflictingChecks = if outcome == NoMatch then conflict bad else []
      }
      where
        outcome
          | not (null good) = MatchesFound
          | progress == Exhaustive && null pending = NoMatch
          | otherwise = Undetermined
    isUnknown (Unknown _) = True
    isUnknown _ = False

isFailure :: Verdict -> Bool
isFailure (Failed _ _) = True
isFailure _ = False

-- Drop checks while the remaining failures still cover the supplied space.
conflict :: [Witness world input] -> [CheckRef]
conflict [] = []
conflict candidates@(example : _) = filter (\ref -> IntSet.member (checkIndex ref) minimal) refs
  where
    refs = map resultCheck (witnessChecks example)
    indexes = IntSet.fromList (map checkIndex refs)
    failures = map failedIndexes candidates
    minimal = List.foldl' removeIfRedundant indexes (reverse refs)
    removeIfRedundant needed ref
      | all (not . IntSet.disjoint smaller) failures = smaller
      | otherwise = needed
      where smaller = IntSet.delete (checkIndex ref) needed
    failedIndexes = IntSet.fromList . map (checkIndex . resultCheck)
      . filter (isFailure . resultVerdict) . witnessChecks

-- | A camera position in metres at a time in seconds. Times on a path must
-- be strictly increasing. A path of one eye tests a single line of sight.
data TimedEye = TimedEye
  { eyeTime :: !Double
  , eyePosition :: !V3
  } deriving (Eq, Show)

-- | A fixed world point or the centre of a named part's bounds. A target
-- part is excluded from its own occlusion test.
data SightTarget = SightPoint !V3 | SightPart !Key deriving (Eq, Show)

data SightQuery = SightQuery
  { sightTarget :: !SightTarget
  , occludingUses :: ![Use]
  , ignoredParts :: ![Key]
  } deriving (Eq, Show)

defaultSight :: SightTarget -> SightQuery
defaultSight target = SightQuery target [Solid, Scenic] []

data SightError
  = EmptyTrajectory
  | NonFiniteEye !TimedEye
  | NonIncreasingTimes !Double !Double
  | InvalidMaximumStep !Double
  | TooManySamples { requestedSamples :: !Natural, sampleLimit :: !Natural }
  | MissingSightPart !Key
  | AmbiguousSightPart !Key
  | InvalidSightTarget !V3
  | InvalidSightPartBounds !Key
  deriving (Eq, Show)

data Occluder = Occluder
  { occluderId :: !Key
  , occluderOwner :: !Key
  , hitFraction :: !Double
  } deriving (Eq, Show)

data SightSample = SightSample
  { sightEye :: !TimedEye
  , sightPoint :: !V3
  , firstOccluder :: !(Maybe Occluder)
  } deriving (Eq, Show)

-- | First and last observed clear samples of a consecutive run. A single
-- clear sample has equal endpoints. Visibility between samples is unmeasured.
data SampledWindow = SampledWindow
  { firstVisibleTime :: !Double
  , lastVisibleTime :: !Double
  } deriving (Eq, Show)

data SightTrace = SightTrace
  { sightSamples :: [SightSample]
  , sightWindows :: [SampledWindow]
  } deriving (Eq, Show)

-- | Subdivide each straight segment independently and include every
-- waypoint. The maximum step is in seconds. The budget includes endpoints.
sampleTrajectory :: Natural -> Double -> [TimedEye] -> Either SightError [TimedEye]
sampleTrajectory budget maxStep waypoints
  | not (finite maxStep) || maxStep <= 0 = Left (InvalidMaximumStep maxStep)
  | otherwise = case waypoints of
      [] -> Left EmptyTrajectory
      start : rest -> do
        validateTrajectory waypoints
        let segments = zip waypoints rest
            steps = map segmentSteps segments
            total = 1 + sum steps
        unless (total <= budget) (Left (TooManySamples total budget))
        let samples = start : concat (zipWith interpolateSegment steps segments)
        validateTrajectory samples
        pure samples
  where
    segmentSteps (start, end) = ceiling ((toRational (eyeTime end) - toRational (eyeTime start)) / toRational maxStep)
    interpolateSegment count (start, end) = map interpolate [1 .. count - 1] ++ [end]
      where
        interpolate step = TimedEye
          (mix fraction (eyeTime start) (eyeTime end))
          (mixPoint fraction (eyePosition start) (eyePosition end))
          where fraction = fromRational (toRational step / toRational count)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

finitePoint :: V3 -> Bool
finitePoint (V3 x y z) = finite x && finite y && finite z

mix :: Double -> Double -> Double -> Double
mix fraction start end = (1 - fraction) * start + fraction * end

mixPoint :: Double -> V3 -> V3 -> V3
mixPoint fraction start end = plus (scale (1 - fraction) start) (scale fraction end)

-- | Check that a trajectory is nonempty, finite, and ordered by time.
validateTrajectory :: [TimedEye] -> Either SightError ()
validateTrajectory [] = Left EmptyTrajectory
validateTrajectory (start : rest) = validateEye start >> go start rest
  where
    go _ [] = Right ()
    go previous (eye : more) = do
      validateEye eye
      unless (eyeTime previous < eyeTime eye) (Left (NonIncreasingTimes (eyeTime previous) (eyeTime eye)))
      go eye more
    validateEye eye = unless (finite (eyeTime eye) && finitePoint (eyePosition eye)) (Left (NonFiniteEye eye))

-- | Trace closed segments from the eyes to a target through compiled parts.
-- A hit includes the blocker and its source node. Equal hit fractions use
-- the smaller part ID. Partially apply this function to reuse the index.
traceSight :: [Part] -> SightQuery -> [TimedEye] -> Either SightError SightTrace
traceSight parts query = tracePath
  where
    tracePath eyes = do
      validateTrajectory eyes
      (point, index) <- prepared
      let samples = map (sample point index) eyes
      pure (SightTrace samples (windows samples))
    prepared = do
      (point, excludedTarget) <- resolveTarget parts (sightTarget query)
      unless (finitePoint point) (Left (InvalidSightTarget point))
      let ignored = case excludedTarget of
            Nothing -> Set.fromList (ignoredParts query)
            Just key -> Set.fromList (key : ignoredParts query)
          uses = Set.fromList (occludingUses query)
          blocks part = Set.member (purpose part) uses && Set.notMember (partId part) ignored
      boxes <- traverse checkedBounds (filter blocks parts)
      pure (point, Spatial.build boxes)
    checkedBounds part =
      let box@(Bounds low high) = Geometry.bounds part
      in if finitePoint low && finitePoint high
          then Right (box, part)
          else Left (InvalidSightPartBounds (partId part))

resolveTarget :: [Part] -> SightTarget -> Either SightError (V3, Maybe Key)
resolveTarget _ (SightPoint point) = Right (point, Nothing)
resolveTarget parts (SightPart key) = case filter ((== key) . partId) parts of
  [] -> Left (MissingSightPart key)
  [part] -> let Bounds low high = Geometry.bounds part
            in Right (mixPoint 0.5 low high, Just key)
  _ -> Left (AmbiguousSightPart key)

sample :: V3 -> Spatial.Index Part -> TimedEye -> SightSample
sample point index eye = SightSample eye point closest
  where
    start = eyePosition eye
    closest = List.foldl' nearer Nothing (Spatial.along start point index)
    nearer previous part = case Geometry.segmentHit start point part of
      Nothing -> previous
      Just fraction -> case previous of
        Just old | (hitFraction old, occluderId old) <= (fraction, partId part) -> previous
        _ -> Just (Occluder (partId part) (owner part) fraction)

windows :: [SightSample] -> [SampledWindow]
windows samples = case dropWhile blocked samples of
  [] -> []
  first : rest ->
    let (visible, after) = span (not . blocked) rest
        start = eyeTime (sightEye first)
        end = List.foldl' (\_ s -> eyeTime (sightEye s)) start visible
    in SampledWindow start end : windows after
  where blocked = isJust . firstOccluder

-- | Require at least one unobstructed sample on the route.
sightCheck :: SightQuery -> Check [Part] [TimedEye]
sightCheck query = Check sightLabel (\parts -> sightVerdict . traceSight parts query)

findSightRoutes :: Natural -> SightQuery -> [Part] -> [[TimedEye]] -> SearchReport [Part] [TimedEye]
findSightRoutes budget query parts = searchInputs budget [rule] parts
  where
    trace = traceSight parts query
    rule = Check sightLabel (\_ -> sightVerdict . trace)

sightLabel :: String
sightLabel = "Target visible along route"

sightVerdict :: Either SightError SightTrace -> Verdict
sightVerdict (Left problem) = Unknown (show problem)
sightVerdict (Right trace) = case sightWindows trace of
  [] -> Failed "At least one clear sample" "All samples blocked"
  visible -> Passed (show visible)
