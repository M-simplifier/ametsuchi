module ObserveTests (tests) where

import Ametsuchi.Codec (parseWorld, worldJson)
import qualified Ametsuchi.Compile as Compile
import Ametsuchi.Json (decode, encode)
import Ametsuchi.Observe
import Ametsuchi.Observe.Street
import Ametsuchi.Types (Edit (Move), Part (..), Pose (..), Shape (..), Use (..), V3 (..))
import Control.Monad (forM_, unless)
import Data.Ratio ((%))

tests :: IO ()
tests = do
  searchEvidence
  searchBounds
  trajectoryTests
  visibilityTests
  exactStreet
  inverseStreet
  editablePreview

searchEvidence :: IO ()
searchEvidence = do
  let movement :: Observation (Maybe Int) Int Int
      movement = Observation "Arrival" $ \world input ->
        maybe (Left "Starting point is missing") (Right . (+ input)) world
      keepArrival = preserve movement (Just 5) 2
      worlds = searchWorlds 3 [keepArrival] 2 [Just 5, Just 2, Nothing]
      inputs = searchInputs 3 [keepArrival] (Just 5) [0, 2, 3]
  check "world search returns all three kinds of witness" $
    evaluatedCandidates worlds == 3 && searchProgress worlds == Exhaustive
    && searchOutcome worlds == MatchesFound
    && map witnessWorld (matches worlds) == [Just 5]
    && map verdicts (rejected worlds) == [[Failed "7" "4"]]
    && map verdicts (unresolved worlds) == [[Unknown "Starting point is missing"]]
  check "input search keeps the fixed world and replays the found route" $
    map witnessInput (matches inputs) == [2]
    && map (replay [keepArrival]) (matches inputs) == matches inputs
    && map witnessWorld (matches inputs) == [Just 5]
  let near reference actual = abs (reference - actual) <= 1
      keepNear = preserveBy near movement (Just 5) 2
  check "nearby candidates compare with the original reference value" $
    map witnessWorld (matches (searchWorlds 3 [keepNear] 2 [Just 5, Just 6, Just 7]))
    == [Just 5, Just 6]
  let missingReference = preserve movement Nothing 2
  check "a missing reference remains unresolved" $
    searchOutcome (searchWorlds 1 [missingReference] 2 [Just 5]) == Undetermined

searchBounds :: IO ()
searchBounds = do
  let value :: Observation Int () Int
      value = Observation "Position" (\world () -> Right world)
      needZero = expect value 0
      needOne = expect value 1
      unknown = Check "Cloud cover" (\_ () -> Unknown "No reading")
      conflict = searchWorlds 2 [needZero, needOne, unknown] () [0, 1]
  check "an exhaustive conflict names the irreducible pair of checks" $
    searchOutcome conflict == NoMatch && searchProgress conflict == Exhaustive
    && conflictingChecks conflict == [CheckRef 0 "Position", CheckRef 1 "Position"]
    && null (unresolved conflict)
  let partial = searchWorlds 1 [needOne] () [0 ..]
      empty = searchWorlds 0 [needOne] () []
      skipped = searchWorlds 0 [needOne] () [1]
      found = searchWorlds 2 [needOne] () [0 ..]
  check "a budget cuts off an unbounded candidate stream" $
    evaluatedCandidates partial == 1 && searchProgress partial == BudgetReached
    && searchOutcome partial == Undetermined && null (conflictingChecks partial)
  check "a zero budget can distinguish empty and unsearched domains" $
    searchOutcome empty == NoMatch && searchProgress empty == Exhaustive
    && searchOutcome skipped == Undetermined && searchProgress skipped == BudgetReached
  check "a match and unfinished search can coexist" $
    map witnessWorld (matches found) == [1]
    && searchOutcome found == MatchesFound && searchProgress found == BudgetReached

trajectoryTests :: IO ()
trajectoryTests = do
  let path = [TimedEye 0 (V3 0 1 0), TimedEye 1 (V3 2 1 0), TimedEye 2 (V3 2 1 2)]
  sampled <- right "interpolate a turning path" (sampleTrajectory 5 0.5 path)
  check "interpolation includes each waypoint exactly once" $
    sampled == [ TimedEye 0 (V3 0 1 0), TimedEye 0.5 (V3 1 1 0)
               , TimedEye 1 (V3 2 1 0), TimedEye 1.5 (V3 2 1 1), TimedEye 2 (V3 2 1 2)
               ]
  check "paths are checked against the full sample budget" $
    sampleTrajectory 4 0.5 path == Left (TooManySamples 5 4)
  check "invalid waypoint order and cadence are rejected" $
    sampleTrajectory 5 0.5 (reverse path) == Left (NonIncreasingTimes 2 1)
    && sampleTrajectory 5 0 path == Left (InvalidMaximumStep 0)
  let huge = [TimedEye (-1e308) (V3 0 1 0), TimedEye 1e308 (V3 0 1 0)]
  check "an enormous finite duration reports the budget before interpolation" $
    case sampleTrajectory 2 1e-308 huge of
      Left (TooManySamples needed 2) -> needed > 2
      _ -> False

visibilityTests :: IO ()
visibilityTests = do
  let stand t x = TimedEye t (V3 x 1 0)
      screen = part "screen" "hall" (V3 0 0 3) (Block (V3 1 3 0.5)) Solid
      backWall = part "back-wall" "hall" (V3 0 0 6) (Block (V3 0.8 3 0.5)) Solid
      target = part "marker" "marker" (V3 0 0 8) (Ball 1) Scenic
      trigger = part "zone" "zone" (V3 0 0 1) (Block (V3 12 3 0.5)) Trigger
      parts = [target, backWall, trigger, screen]
      query = defaultSight (SightPart "marker")
      path = [stand 0 (-4), stand 1 0, stand 2 4, stand 3 5]
  trace <- right "trace through a freestanding screen" (traceSight parts query path)
  check "a named target exempts itself and a trigger is transparent by default" $
    sightWindows trace == [SampledWindow 0 0, SampledWindow 2 3]
    && all ((== V3 0 1 8) . sightPoint) (sightSamples trace)
  check "a blocked sample identifies the nearest part and its source" $
    case [hit | sight <- sightSamples trace, Just hit <- [firstOccluder sight]] of
      [Occluder "screen" "hall" fraction] -> abs (fraction - 2.75 / 8) < 1e-12
      _ -> False
  throughScreen <- right "exclude a part from occlusion" $
    traceSight parts (query { ignoredParts = ["screen"] }) [stand 1 0]
  check "excluding one part reveals the next blocker" $
    map (fmap occluderId . firstOccluder) (sightSamples throughScreen) == [Just "back-wall"]
  throughTrigger <- right "treat a trigger as a blocker" $
    traceSight parts (query { occludingUses = [Trigger] }) [stand 1 0]
  check "occluding uses can be set for the observation" $
    map (fmap occluderId . firstOccluder) (sightSamples throughTrigger) == [Just "zone"]

  let cornerRay = defaultSight (SightPoint (V3 0.8 1.8 8))
      ball = part "ball" "ball" (V3 0 0 3) (Ball 1) Solid
  broadphaseOnly <- right "ray through an empty corner of a ball's bounds" $
    traceSight [ball] cornerRay [TimedEye 2 (V3 0.8 1.8 0)]
  check "bounds provide candidates, shape geometry decides the hit" $
    sightWindows broadphaseOnly == [SampledWindow 2 2]
  edge <- right "ray to a screen's front face" $
    traceSight [screen] (defaultSight (SightPoint (V3 0 1 2.75))) [stand 1 0]
  check "contact at the target position blocks a sight point" $
    map (fmap hitFraction . firstOccluder) (sightSamples edge) == [Just 1]
  let tie = screen { partId = "a-copy" }
  forM_ [[target, screen, tie], [tie, target, screen]] $ \scene -> do
    tied <- right "ray across two coincident parts" (traceSight scene query [stand 1 0])
    check "ties have a stable part ID order" $
      map (fmap occluderId . firstOccluder) (sightSamples tied) == [Just "a-copy"]

  let blocked = [stand 1 0]
      clear = [stand 1 4]
      routes = findSightRoutes 3 query parts [blocked, clear, []]
      scenes = searchWorlds 2 [sightCheck query] blocked [[screen, target], [target]]
  check "searching candidate routes finds the alternate angle" $
    map witnessInput (matches routes) == [clear]
    && map witnessInput (rejected routes) == [blocked]
    && map verdicts (unresolved routes) == [[Unknown "EmptyTrajectory"]]
  check "holding the route fixed finds the scene with a clear line" $
    map witnessWorld (matches scenes) == [[target]]
  check "a missing target remains an unknown observation" $
    map verdicts (unresolved (findSightRoutes 1 query [screen] [clear])) == [[Unknown "MissingSightPart \"marker\""]]

exactStreet :: IO ()
exactStreet = do
  original <- right "original window" (mkLampWindow (7 % 2) (9 % 2))
  relocated <- right "relocated window" (mkLampWindow 1 3)
  check "moving the row alters the exact time interval" $
    streetWindow (observeStreet initialStreet baselineTrial) == original
    && streetWindow (observeStreet movedStreet baselineTrial) == relocated
    && not (inLampWindow (7 % 2) original) && not (inLampWindow (9 % 2) original)
  let joint = solveStreet 104 referenceGoal
      timing = solveStreet 104 (StreetGoal (Just original) Nothing)
      flat = searchWorlds 104 (streetChecks referenceGoal) baselineTrial
        (filter ((== 0) . streetOverhang) streetAlternatives)
  check "the relocated row has three timing matches and one with cart clearance" $
    length streetAlternatives == 104 && searchProgress joint == Exhaustive
    && map layout (matches timing) == [(8, 2, 0), (8, 3, 1 % 2), (8, 4, 1)]
    && map layout (matches joint) == [(8, 4, 1)]
  check "flat walls leave two conflicting requirements" $
    searchOutcome flat == NoMatch && map checkLabel (conflictingChecks flat) == ["Lamp window", "Cart clearance"]
  forM_ (initialStreet : streetAlternatives) $ \street -> do
    let atPlane time =
          let distance = streetDepth street / 60
          in (1 - distance) * (6 * (time - 4)) + distance * 12
        rayIsOpen time = abs (atPlane time - streetCentre street) + streetOverhang street < streetWidth street / 2
        window = streetWindow (observeStreet street baselineTrial)
        times = windowStart window : windowEnd window : [index % 24 | index <- [-48 .. 240]]
    check "the exact window agrees with direct ray-to-plane intersections" $
      all (\time -> rayIsOpen time == inLampWindow time window) times
  where
    layout witness = let street = witnessWorld witness
                     in (streetCentre street, streetWidth street, streetOverhang street)

inverseStreet :: IO ()
inverseStreet = do
  let train = trialTrain baselineTrial
  desired <- right "non-grid target window" (mkLampWindow (19 % 5) (47 % 10))
  fit <- right "fit an arbitrary window to the road width" (fitStreetWindow train desired 40 4)
  check "an analytic fit can fall outside the catalogue and still clear the cart" $
    streetCentre fit == 17 % 2 && streetOverhang fit == 11 % 10
    && observeStreet fit baselineTrial == StreetObservation desired True
    && searchOutcome (solveStreet 104 (StreetGoal (Just desired) (Just True))) == NoMatch

  backwards <- right "reverse direction" (mkTrain 4 0 (-6))
  reverseFit <- right "fit a reverse trip" (fitStreetWindow backwards desired 40 4)
  check "a reverse journey produces the same ordered target interval" $
    observeStreet reverseFit (baselineTrial { trialTrain = backwards }) == StreetObservation desired True
  tall <- right "cart tall enough to reach an overhang" (mkCart 3 4 (1 % 4))
  check "a cart reaching the overhang uses the narrower aperture" $
    not (cartClear (observeStreet fit (baselineTrial { trialCart = tall })))

  faster <- right "new trip through the relocated row" (mkTrain 4 (-12) 12)
  let alternate = baselineTrial { trialTrain = faster }
      routes = searchInputs 2 (streetChecks referenceGoal) movedStreet [baselineTrial, alternate]
  check "a fixed relocated row can recover the original view under a different train input" $
    map witnessInput (matches routes) == [alternate] && map witnessWorld (matches routes) == [movedStreet]

editablePreview :: IO ()
editablePreview = do
  let train = trialTrain baselineTrial
      query = defaultSight (SightPart "signal-lamp")
      eyes = [streetEyeAt train 4]
      probe build = right "trace compiled street" (traceSight (Compile.parts build) query eyes)
  forM_ (initialStreet : streetAlternatives) $ \street -> do
    let world = streetWorld street
    json <- right "decode exported street file" (decode (encode (worldJson world)))
    loaded <- right "load street source" (parseWorld json)
    check "a street world round-trips through JSON" (loaded == world)
    _ <- right "compile exported street" (Compile.compile loaded)
    pure ()
  original <- right "compile the original scene" (Compile.compile (streetWorld initialStreet))
  moved <- right "move the named row through a regular edit" (Compile.apply original [Move "row" (Pose (V3 4 0 40) 0)])
  forM_ (matches (solveStreet 104 referenceGoal)) $ \witness -> do
    fitted <- right "compile a fitted scene" (Compile.compile (streetWorld (witnessWorld witness)))
    before <- probe original
    occluded <- probe moved
    after <- probe fitted
    check "the actual edited geometry loses and then regains the original sight at four seconds" $
      sightWindows before == [SampledWindow 4 4] && null (sightWindows occluded)
      && sightWindows after == [SampledWindow 4 4]

verdicts :: Witness world input -> [Verdict]
verdicts = map resultVerdict . witnessChecks

part :: String -> String -> V3 -> Shape -> Use -> Part
part key node position geometry use = Part key node (Pose position 0) geometry "#ffffff" use []

check :: String -> Bool -> IO ()
check name holds = unless holds (ioError (userError name))

right :: Show problem => String -> Either problem value -> IO value
right name = either (ioError . userError . (\problem -> name ++ " (" ++ show problem ++ ")")) pure
