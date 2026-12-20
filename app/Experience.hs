module Experience (solve, witness, baseline, trace, search) where

import Ametsuchi.Codec (editJson, parseEdit, parseVec, vecJson, worldJson)
import qualified Ametsuchi.Compile as Compile
import Ametsuchi.Compile (Build)
import Ametsuchi.Json (J (..))
import Ametsuchi.Observe
import Ametsuchi.Observe.Street
import Ametsuchi.Types (Edit, Key, Use (..), World)
import Control.Monad (when)
import Data.Bifunctor (first)
import Data.List (find, intercalate)
import Data.Maybe (isJust, isNothing)
import Data.Ratio ((%), denominator, numerator)
import qualified Data.Set as Set
import Numeric.Natural (Natural)
import Text.Read (readMaybe)

baseline :: World
baseline = streetWorld initialStreet

witness :: Int -> Either String World
witness index
  | index < 0 = Left "Witness index must be nonnegative."
  | otherwise = case drop index (matches (solveStreet 104 referenceGoal)) of
      found : _ -> Right (streetWorld (witnessWorld found))
      [] -> Left ("No witness at index " ++ show index ++ ".")

data Fit = Fit !Rational !Rational

data SolveOptions = SolveOptions
  { solveBudget :: !Natural
  , solveGoal :: !StreetGoal
  , solveTrial :: !StreetTrial
  , solveFit :: !(Maybe Fit)
  }

solve :: [String] -> Either String J
solve args = do
  options <- parseSolve (SolveOptions 104 referenceGoal baselineTrial Nothing) args
  let goal = solveGoal options
      trial = solveTrial options
      budget = solveBudget options
  (mode, domain) <- case solveFit options of
    Nothing -> Right ("catalogue", streetAlternatives)
    Just (Fit depth width) -> case wantedWindow goal of
      Nothing -> Left "--fit needs a target window. Choose --window START END."
      Just window -> do
        street <- fromStreet (fitStreetWindow (trialTrain trial) window depth width)
        Right ("fit", [street])
  let timing = searchWorlds budget (streetChecks (goal { wantedCartClearance = Nothing })) trial domain
      joint = searchWorlds budget (streetChecks goal) trial domain
  pure $ Obj (reportFields joint ++
    [ ("mode", Str mode)
    , ("arguments", Arr (map Str args))
    , ("timingMatches", number (length (matches timing)))
    , ("jointMatches", number (length (matches joint)))
    , ("goal", goalJson goal)
    , ("original", observationJson (observeStreet initialStreet trial))
    , ("relocated", observationJson (observeStreet movedStreet trial))
    , ("timingAlternatives", Arr (map (streetWitnessJson False) (matches timing)))
    , ("matches", Arr (map (streetWitnessJson True) (matches joint)))
    ])

parseSolve :: SolveOptions -> [String] -> Either String SolveOptions
parseSolve options args = case args of
  [] -> Right options
  "--budget" : raw : rest -> case digits raw of
    Nothing -> Left "--budget requires a nonnegative integer."
    Just budget -> parseSolve (options { solveBudget = fromInteger budget }) rest
  "--window" : from : to : rest -> do
    start <- exactArgument "--window start" from
    end <- exactArgument "--window end" to
    goal <- mkLampWindow start end
    nextGoal (solveGoal options) { wantedWindow = Just goal } rest
  "--any-window" : rest -> nextGoal (solveGoal options) { wantedWindow = Nothing } rest
  "--cart" : raw : rest -> do
    clearance <- case raw of
      "clear" -> Right (Just True)
      "blocked" -> Right (Just False)
      "any" -> Right Nothing
      _ -> Left "--cart requires clear, blocked, or any."
    nextGoal (solveGoal options) { wantedCartClearance = clearance } rest
  "--train" : rawTime : rawX : rawVelocity : rest -> do
    time <- exactArgument "--train time" rawTime
    x <- exactArgument "--train X" rawX
    velocity <- exactArgument "--train velocity" rawVelocity
    train <- fromStreet (mkTrain time x velocity)
    nextTrial (solveTrial options) { trialTrain = train } rest
  "--cart-size" : rawWidth : rawHeight : rawMargin : rest -> do
    width <- exactArgument "--cart-size width" rawWidth
    height <- exactArgument "--cart-size height" rawHeight
    margin <- exactArgument "--cart-size margin" rawMargin
    cart <- fromStreet (mkCart width height margin)
    nextTrial (solveTrial options) { trialCart = cart } rest
  "--fit" : rawDepth : rawWidth : rest -> do
    depth <- exactArgument "--fit depth" rawDepth
    width <- exactArgument "--fit width" rawWidth
    parseSolve (options { solveFit = Just (Fit depth width) }) rest
  flag : _ -> Left ("Unknown or incomplete solve option " ++ show flag ++ ".")
  where
    nextGoal goal = parseSolve (options { solveGoal = goal })
    nextTrial trial = parseSolve (options { solveTrial = trial })

fromStreet :: Either StreetError a -> Either String a
fromStreet = first explain
  where
    explain problem = case problem of
      DepthOutsideTrackAndLamp _ -> "The row depth must be between 0 m and 60 m."
      NonPositiveRoadWidth _ -> "The road width must be positive."
      InvalidOverhang _ -> "The requested window cannot fit at that depth and road width."
      LayoutOutsideExportPrecision -> "The layout is outside the editable scene's coordinate precision."
      InvalidStreetPreview issues -> unlines issues
      StationaryTrain -> "The train velocity must be nonzero."
      NonPositiveCartWidth _ -> "The cart width must be positive."
      NonPositiveCartHeight _ -> "The cart height must be positive."
      NegativeCartMargin _ -> "The cart's side margin must be nonnegative."

exactArgument :: String -> String -> Either String Rational
exactArgument name text = maybe (Left (name ++ " requires an integer, decimal, or fraction.")) Right parsed
  where
    parsed = case text of
      '-' : rest -> negate <$> unsigned rest
      '+' : rest -> unsigned rest
      _ -> unsigned text
    unsigned input = case break (`elem` ("./" :: String)) input of
      (whole, []) -> fromInteger <$> digits whole
      (whole, '.' : fractional) -> do
        start <- digits whole
        end <- digits fractional
        let scale = 10 ^ length fractional
        pure ((start * scale + end) % scale)
      (top, '/' : bottom) -> do
        n <- digits top
        d <- digits bottom
        if d > 0 then Just (n % d) else Nothing
      _ -> Nothing

digits :: String -> Maybe Integer
digits raw
  | not (null raw) && all (\c -> '0' <= c && c <= '9') raw = readMaybe raw
  | otherwise = Nothing

streetWitnessJson :: Bool -> Witness Street StreetTrial -> J
streetWitnessJson includeWorld result = Obj $
  [ ("layout", Obj
      [ ("depth", exact (streetDepth street))
      , ("centre", exact (streetCentre street))
      , ("roadWidth", exact (streetWidth street))
      , ("overhang", exact (streetOverhang street))
      ])
  , ("observation", observationJson (observeStreet street (witnessInput result)))
  ] ++ [("world", worldJson (streetWorld street)) | includeWorld]
  where street = witnessWorld result

observationJson :: StreetObservation -> J
observationJson observation = Obj
  [("window", windowJson (streetWindow observation)), ("cartClear", Boolean (cartClear observation))]

goalJson :: StreetGoal -> J
goalJson goal = Obj
  [("window", maybe Null windowJson (wantedWindow goal)), ("cartClear", maybe Null Boolean (wantedCartClearance goal))]

windowJson :: LampWindow -> J
windowJson window = Obj [("start", exact (windowStart window)), ("end", exact (windowEnd window))]

exact :: Rational -> J
exact value = Str $ if denominator value == 1
  then show (numerator value)
  else show (numerator value) ++ "/" ++ show (denominator value)

data Sampling = Sampling !Natural !(Maybe Double)

data Probe = Probe
  { probeQuery :: !SightQuery
  , probeEyes :: ![TimedEye]
  , probeSampling :: !Sampling
  }

trace :: Build -> J -> Either String J
trace build request = do
  probe <- at "trace" (parseProbe request)
  observed <- observeBuild (probeQuery probe) build (probeEyes probe)
  pure $ Obj
    [ ("revision", Str (Compile.revision build))
    , ("target", targetJson (sightTarget (probeQuery probe)))
    , ("windows", windowsJson observed)
    , ("samples", Arr (map sampleJson (sightSamples observed)))
    ]

parseProbe :: J -> Either String Probe
parseProbe body = do
  fields <- object ["target", "path", "step", "sampleBudget", "occluders", "ignore"] body
  target <- required fields "target" parseTarget
  query <- SightQuery target
    <$> optional fields "occluders" (list parseUse) (occludingUses (defaultSight target))
    <*> optional fields "ignore" (list string) []
  sampling <- Sampling
    <$> optional fields "sampleBudget" natural 4096
    <*> optional fields "step" (fmap Just . finiteNumber) Nothing
  eyes <- required fields "path" (parsePath sampling)
  pure (Probe query eyes sampling)

parseTarget :: J -> Either String SightTarget
parseTarget value = do
  fields <- object ["part", "point"] value
  case fields of
    [("part", partValue)] -> SightPart <$> at ".part" (string partValue)
    [("point", pointValue)] -> SightPoint <$> at ".point " (parseVec pointValue)
    _ -> Left " requires exactly one of part and point."

parseUse :: J -> Either String Use
parseUse (Str "solid") = Right Solid
parseUse (Str "scenic") = Right Scenic
parseUse (Str "trigger") = Right Trigger
parseUse _ = Left " must be solid, scenic, or trigger."

parsePath :: Sampling -> J -> Either String [TimedEye]
parsePath (Sampling budget step) input = do
  eyes <- list parseEye input
  case step of
    Just cadence -> sightResult (sampleTrajectory budget cadence eyes)
    Nothing -> do
      let count = fromIntegral (length eyes)
      when (count > budget) (sightResult (Left (TooManySamples count budget)))
      sightResult (validateTrajectory eyes)
      Right eyes

parseEye :: J -> Either String TimedEye
parseEye input = do
  fields <- object ["time", "at"] input
  TimedEye <$> required fields "time" finiteNumber <*> required fields "at" (at " " . parseVec)

observeBuild :: SightQuery -> Build -> [TimedEye] -> Either String SightTrace
observeBuild query build = sightResult . traceSight (Compile.parts build) query

sightResult :: Either SightError a -> Either String a
sightResult = first explain
  where
    explain problem = case problem of
      EmptyTrajectory -> " needs at least one eye position."
      NonFiniteEye _ -> " contains a non-finite eye position or time."
      NonIncreasingTimes before after -> " needs increasing times. Got " ++ show before ++ " followed by " ++ show after ++ "."
      InvalidMaximumStep _ -> " needs a positive, finite step."
      TooManySamples needed limit -> " needs " ++ show needed ++ " samples with a budget of " ++ show limit ++ "."
      MissingSightPart key -> "Sight target part " ++ show key ++ " is missing."
      AmbiguousSightPart key -> "Sight target part " ++ show key ++ " is ambiguous."
      InvalidSightTarget _ -> "The sight target position must be finite."
      InvalidSightPartBounds key -> "Sight part " ++ show key ++ " has non-finite bounds."

targetJson :: SightTarget -> J
targetJson (SightPart key) = Obj [("part", Str key)]
targetJson (SightPoint point) = Obj [("point", vecJson point)]

eyeFields :: TimedEye -> Fields
eyeFields eye = [("time", Num (eyeTime eye)), ("at", vecJson (eyePosition eye))]

sampleJson :: SightSample -> J
sampleJson sample = Obj (eyeFields (sightEye sample) ++
  [ ("targetAt", vecJson (sightPoint sample))
  , ("visible", Boolean (isNothing (firstOccluder sample)))
  , ("blocker", maybe Null blockerJson (firstOccluder sample))
  ])

blockerJson :: Occluder -> J
blockerJson blocker = Obj
  [ ("part", Str (occluderId blocker)), ("owner", Str (occluderOwner blocker))
  , ("fraction", Num (hitFraction blocker))
  ]

windowsJson :: SightTrace -> J
windowsJson observed = Arr
  [ Obj [("start", Num (firstVisibleTime window)), ("end", Num (lastVisibleTime window))]
  | window <- sightWindows observed
  ]

data Candidate = Candidate
  { candidateId :: !String
  , candidateEdits :: ![Edit]
  }

data Route = Route
  { routeId :: !String
  , routeEyes :: ![TimedEye]
  }

data Constraint = PreserveWindows | VisibleAt !Double | BlockedAt !Double !(Maybe Key)

data Job = Job
  { jobCandidate :: !Candidate
  , jobRoute :: !Route
  , jobBuild :: Either String Build
  , jobSight :: Either String SightTrace
  }

search :: Build -> J -> Either String J
search base request = at "search" $ do
  fields <- object ["probe", "candidates", "routes", "constraints", "budget", "includeWorlds"] request
  probe <- required fields "probe" parseProbe
  candidates <- required fields "candidates" (list parseCandidate)
  others <- optional fields "routes" (list (parseRoute (probeSampling probe))) []
  constraints <- optional fields "constraints" (list parseConstraint) [PreserveWindows]
  budget <- optional fields "budget" natural 100
  includeWorlds <- optional fields "includeWorlds" boolean False
  uniqueIds "candidate" (map candidateId candidates)
  let originalRoute = Route "reference" (probeEyes probe)
      routes = originalRoute : others
  uniqueIds "route" (map routeId routes)
  let query = probeQuery probe
      reference = observeBuild query base (probeEyes probe)
      referenceJob = Job (Candidate "reference" []) originalRoute (Right base) reference
      checks = compileCheck : map (constraintCheck referenceJob) constraints
      report = searchWorlds budget checks () (concatMap (jobsFor base query routes) candidates)
  pure $ Obj (reportFields report ++
    [ ("baseRevision", Str (Compile.revision base))
    , ("reference", observationResultJson reference)
    , ("matches", Arr (map (jobWitnessJson query includeWorlds) (matches report)))
    , ("rejected", Arr (map (jobWitnessJson query False) (rejected report)))
    , ("unresolved", Arr (map (jobWitnessJson query False) (unresolved report)))
    ])

parseCandidate :: J -> Either String Candidate
parseCandidate input = do
  fields <- object ["id", "edits"] input
  Candidate <$> required fields "id" string <*> required fields "edits" (list (at " " . parseEdit))

parseRoute :: Sampling -> J -> Either String Route
parseRoute sampling input = do
  fields <- object ["id", "path"] input
  Route <$> required fields "id" string <*> required fields "path" (parsePath sampling)

parseConstraint :: J -> Either String Constraint
parseConstraint input = do
  fields <- object ["kind", "time", "part"] input
  kind <- required fields "kind" string
  let time = required fields "time" finiteNumber
  case kind of
    "preserve-windows" -> only ["kind"] fields *> Right PreserveWindows
    "visible-at" -> only ["kind", "time"] fields *> (VisibleAt <$> time)
    "blocked-at" -> BlockedAt <$> time <*> optional fields "part" (fmap Just . string) Nothing
    _ -> Left (" has unknown constraint kind " ++ show kind ++ ".")

jobsFor :: Build -> SightQuery -> [Route] -> Candidate -> [Job]
jobsFor base query routes candidate =
  [Job candidate route built (observe (routeEyes route)) | route <- routes]
  where
    built = first (intercalate "\n") (Compile.apply base (candidateEdits candidate))
    observe = either (const . Left) (observeBuild query) built

compileCheck :: Check Job ()
compileCheck = Check "Editable world" (\job () -> either Unknown (Passed . Compile.revision) (jobBuild job))

constraintCheck :: Job -> Constraint -> Check Job ()
constraintCheck reference constraint = case constraint of
  PreserveWindows -> preserve windowObservation reference ()
  VisibleAt time -> expect (visibility "Visibility" isNothing time) True
  BlockedAt time Nothing -> expect (visibility "Occlusion" isJust time) True
  BlockedAt time (Just key) -> expect (Observation (label "First blocker" time) blocker) (Just key)
    where blocker job () = fmap occluderId . firstOccluder <$> sampleAt time job
  where
    windowObservation = Observation "Sampled visibility windows" (\job () -> sightWindows <$> jobSight job)
    visibility aspect classify time = Observation (label aspect time) $ \job () ->
      classify . firstOccluder <$> sampleAt time job
    label aspect time = aspect ++ " at " ++ show time ++ " s"

sampleAt :: Double -> Job -> Either String SightSample
sampleAt time job = do
  observed <- jobSight job
  maybe (Left ("No sample at " ++ show time ++ " s. Add an eye waypoint at that time.")) Right
    (find ((== time) . eyeTime . sightEye) (sightSamples observed))

jobWitnessJson :: SightQuery -> Bool -> Witness Job () -> J
jobWitnessJson query includeWorlds result = Obj $
  [ ("candidate", Str (candidateId candidate))
  , ("route", Str (routeId route))
  , ("edits", Arr (map editJson (candidateEdits candidate)))
  , ("checks", Arr (map checkJson (witnessChecks result)))
  , ("result", observationResultJson (jobSight job))
  , ("replay", replayJson query (routeEyes route))
  ] ++ case jobBuild job of
    Left _ -> []
    Right world -> ("revision", Str (Compile.revision world))
      : [("world", worldJson (Compile.source world)) | includeWorlds]
  where
    job = witnessWorld result
    route = jobRoute job
    candidate = jobCandidate job

replayJson :: SightQuery -> [TimedEye] -> J
replayJson query eyes = Obj
  [ ("target", targetJson (sightTarget query))
  , ("path", Arr (map (Obj . eyeFields) eyes))
  , ("sampleBudget", number (length eyes))
  , ("occluders", Arr (map (Str . useName) (occludingUses query)))
  , ("ignore", Arr (map Str (ignoredParts query)))
  ]
  where
    useName Solid = "solid"
    useName Scenic = "scenic"
    useName Trigger = "trigger"

observationResultJson :: Either String SightTrace -> J
observationResultJson (Left problem) = Obj [("state", Str "unknown"), ("reason", Str problem)]
observationResultJson (Right observed) = Obj
  [("state", Str "measured"), ("windows", windowsJson observed), ("sampleCount", number (length (sightSamples observed)))]

reportFields :: SearchReport world input -> Fields
reportFields report =
  [ ("evaluated", number (evaluatedCandidates report))
  , ("progress", Str progress)
  , ("outcome", Str outcome)
  , ("conflicts", Arr (map (Obj . checkRefFields) (conflictingChecks report)))
  ]
  where
    progress = case searchProgress report of
      Exhaustive -> "exhaustive"
      BudgetReached -> "budget-reached"
    outcome = case searchOutcome report of
      MatchesFound -> "matches-found"
      NoMatch -> "no-match"
      Undetermined -> "undetermined"

checkJson :: CheckResult -> J
checkJson result = Obj (checkRefFields (resultCheck result) ++ details (resultVerdict result))
  where
    details (Passed evidence) = [("state", Str "passed"), ("observed", Str evidence)]
    details (Failed expected observed) = [("state", Str "failed"), ("expected", Str expected), ("observed", Str observed)]
    details (Unknown problem) = [("state", Str "unknown"), ("reason", Str problem)]

checkRefFields :: CheckRef -> Fields
checkRefFields ref = [("index", number (checkIndex ref)), ("name", Str (checkLabel ref))]

type Fields = [(String, J)]

at :: String -> Either String a -> Either String a
at prefix = first (prefix ++)

object :: [String] -> J -> Either String Fields
object allowed (Obj fields) = do
  only allowed fields
  uniqueIds "property" (map fst fields)
  pure fields
object _ _ = Left " must be an object."

only :: [String] -> Fields -> Either String ()
only allowed fields = case find (`notElem` allowed) (map fst fields) of
  Nothing -> Right ()
  Just field -> Left (" has unknown property " ++ show field ++ ".")

uniqueIds :: String -> [String] -> Either String ()
uniqueIds kind = go Set.empty
  where
    go _ [] = Right ()
    go seen (key : rest)
      | Set.member key seen = Left (" contains duplicate " ++ kind ++ " " ++ show key ++ ".")
      | otherwise = go (Set.insert key seen) rest

required :: Fields -> String -> (J -> Either String a) -> Either String a
required fields name parser = at ('.' : name) $
  maybe (Left " is required.") parser (lookup name fields)

optional :: Fields -> String -> (J -> Either String a) -> a -> Either String a
optional fields name parser fallback = at ('.' : name) $
  maybe (Right fallback) parser (lookup name fields)

list :: (J -> Either String a) -> J -> Either String [a]
list parser (Arr items) = traverse (\(index, item) -> at ("[" ++ show index ++ "]") (parser item)) (zip [0 :: Int ..] items)
list _ _ = Left " must be an array."

string :: J -> Either String String
string (Str value) | not (null value) = Right value
string _ = Left " must be a nonempty string."

boolean :: J -> Either String Bool
boolean (Boolean value) = Right value
boolean _ = Left " must be a boolean."

finiteNumber :: J -> Either String Double
finiteNumber (Num value) | not (isNaN value || isInfinite value) = Right value
finiteNumber _ = Left " must be a finite number."

natural :: J -> Either String Natural
natural (Num value)
  | 0 <= value && value <= 9007199254740991
  , (whole, 0) <- properFraction value :: (Integer, Double) = Right (fromInteger whole)
natural _ = Left " must be an exact nonnegative integer."

number :: Integral a => a -> J
number = Num . fromIntegral
