-- | Check intended walking surfaces and vertical standing clearance at named
-- points. A game can supply its own support and occupied-column queries.
module Ametsuchi.Audit
  ( AuditRules (..), defaultAuditRules, maxAuditProbes
  , SupportSample (..), CrossSection (..)
  , AuditScene (..), Floor (..), StandingColumn (..), SolidSpan (..), buildScene
  , AuditError (..), AuditReport (..), SampleReport (..), ProbeReport (..), passed
  , Witness (..), Issue (..), Severity (..)
  , LocatedWitness (..), AuditChange (..), compareReports
  , audit, auditJson, auditDiffJson
  ) where

import Ametsuchi.Codec (parseEdit, parseVec, vecJson)
import Ametsuchi.Compile (Build)
import Ametsuchi.Json (J (..))
import Ametsuchi.Types (Edit, Key, Part (partId, purpose), Use (Solid), V3 (..), plus, rotate)
import qualified Ametsuchi.Compile as Compile
import qualified Ametsuchi.Geometry as Geometry
import qualified Ametsuchi.Spatial as Spatial
import Control.Monad (foldM, unless, when)
import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

data AuditRules = AuditRules
  { standingHeight :: !Double
  , heightTolerance :: !Double
  } deriving (Eq, Show)

defaultAuditRules :: AuditRules
defaultAuditRules = AuditRules 1.8 0.03

maxAuditProbes :: Int
maxAuditProbes = 4096

-- | The centre and side probes all assert the same world-space foot Y.
data SupportSample = SupportSample
  { sampleId :: !Key
  , supportId :: !Key
  , intendedFeet :: !V3
  , crossSection :: !(Maybe CrossSection)
  } deriving (Eq, Show)

-- | Sample the centre and this many equally spaced offsets on each side.
-- Positive offsets point along local +X at the given yaw.
data CrossSection = CrossSection
  { sectionYaw :: !Double
  , sectionHalfWidth :: !Double
  , stepsPerSide :: !Int
  } deriving (Eq, Show)

data Floor
  = FloorMissing
  | FloorNonSolid
  | FloorOutside
  | FloorHeight !Double
  deriving (Eq, Show)

-- | The vertical segment from the standing feet to the given world Y.
data StandingColumn = StandingColumn
  { columnFeet :: !V3
  , columnHeadY :: !Double
  } deriving (Eq, Show)

-- | A closed occupied interval at the column's X and Z. Distinct spans of
-- the same solid may share a key, for example overhangs and a terrain floor.
data SolidSpan = SolidSpan
  { solidId :: !Key
  , solidBottom :: !Double
  , solidTop :: !Double
  } deriving (Eq, Show)

data AuditScene = AuditScene
  { floorAt :: Key -> V3 -> Floor
  , solidsIn :: StandingColumn -> [SolidSpan]
  }

-- | Query all visible compiled parts marked 'Solid'. The spatial index
-- bounds the obstruction queries, with analytic tests for the candidates.
buildScene :: Build -> AuditScene
buildScene build = AuditScene namedFloor columnSolids
  where
    namedFloor key (V3 x _ z) = case Compile.part build key of
      Nothing -> FloorMissing
      Just item
        | purpose item /= Solid -> FloorNonSolid
        | otherwise -> maybe FloorOutside FloorHeight (Geometry.topAt item x z)
    columnSolids (StandingColumn feet@(V3 x y z) headY) =
      [ SolidSpan (partId item) contact (max contact (min headY topY))
      | item <- Spatial.along feet headPoint (Compile.index build)
      , purpose item == Solid
      , Just fraction <- [Geometry.segmentHit feet headPoint item]
      , Just topY <- [Geometry.topAt item x z]
      , let contact = if fraction == 1 then headY else y + fraction * (headY - y)
      ]
      where
        headPoint = V3 x headY z

data AuditError
  = InvalidStandingHeight !Double
  | InvalidHeightTolerance !Double
  | NoSamples
  | ProbeBudgetExceeded
  | InvalidSampleId !Key
  | DuplicateSampleId !Key
  | InvalidSupportId !Key
  | InvalidSamplePoint !Key !V3
  | InvalidCrossSection !Key !CrossSection
  | InvalidFloorHeight !Key !Double
  | UnrepresentableColumn !Key !StandingColumn
  | InvalidSolidSpan !Key !SolidSpan
  deriving (Eq, Show)

data Issue
  = MissingTarget | NonSolidTarget | OutsideTarget
  | FloorTooLow | FloorTooHigh | FeetCovered | LowHeadroom
  deriving (Eq, Ord, Show)

-- | Metres short of the configured tolerance or standing height. Failure to
-- find a usable support is ranked above a measurable shortfall.
data Severity = Deficit !Double | Unavailable
  deriving (Eq, Ord, Show)

data Witness = Witness
  { witnessIssue :: !Issue
  , witnessPart :: !Key
  , witnessAt :: !V3
  , severity :: !Severity
  } deriving (Eq, Show)

data ProbeReport = ProbeReport
  { probeOffset :: !Double
  , probeAt :: !V3
  , standingFeet :: !V3
  , actualTop :: !(Maybe Double)
  , headroom :: !Double  -- ^ Capped at the configured standing height.
  , witnesses :: ![Witness]
  } deriving (Eq, Show)

data SampleReport = SampleReport
  { reportedSample :: !SupportSample
  , probes :: ![ProbeReport]
  } deriving (Eq, Show)

newtype AuditReport = AuditReport { samples :: [SampleReport] }
  deriving (Eq, Show)

passed :: AuditReport -> Bool
passed = all (all (null . witnesses) . probes) . samples

-- | Audit identical requested positions against successive worlds to compare
-- the findings. A valid measured floor within tolerance sets the standing Y.
audit :: AuditRules -> AuditScene -> [SupportSample] -> Either AuditError AuditReport
audit rules scene requested = do
  validate rules requested
  AuditReport <$> traverse sampleReport requested
  where
    sampleReport sample = SampleReport sample <$> case crossSection sample of
      Nothing -> (: []) <$> probe sample 0 (intendedFeet sample)
      Just section -> traverse (crossProbe sample section) [-stepsPerSide section .. stepsPerSide section]
    crossProbe sample section step =
      let offset = sectionHalfWidth section * (fromIntegral step / fromIntegral (stepsPerSide section))
          point = plus (intendedFeet sample) (rotate (sectionYaw section) (V3 offset 0 0))
      in probe sample offset point
    probe sample offset point = do
      unless (finitePoint point) (Left (InvalidSamplePoint (sampleId sample) point))
      auditProbe rules scene sample offset point

validate :: AuditRules -> [SupportSample] -> Either AuditError ()
validate rules requested = do
  unless (finite height && height > 0) (Left (InvalidStandingHeight height))
  unless (finite tolerance && tolerance >= 0) (Left (InvalidHeightTolerance tolerance))
  when (null requested) (Left NoSamples)
  _ <- foldM checkSample (Set.empty, 0) requested
  pure ()
  where
    height = standingHeight rules
    tolerance = heightTolerance rules
    checkSample (seen, count) sample = do
      let key = sampleId sample
          feet = intendedFeet sample
      unless (validId key) (Left (InvalidSampleId key))
      when (Set.member key seen) (Left (DuplicateSampleId key))
      unless (validId (supportId sample)) (Left (InvalidSupportId key))
      unless (finitePoint feet) (Left (InvalidSamplePoint key feet))
      crossProbeCount <- case crossSection sample of
        Nothing -> pure 1
        Just section@(CrossSection angle width steps) -> do
          unless (finite angle && finite width && width > 0 && steps >= 1)
            (Left (InvalidCrossSection key section))
          when (steps > (maxAuditProbes - 1) `div` 2) (Left ProbeBudgetExceeded)
          pure (1 + 2 * steps)
      when (count + crossProbeCount > maxAuditProbes) (Left ProbeBudgetExceeded)
      pure (Set.insert key seen, count + crossProbeCount)

validId :: Key -> Bool
validId = any (not . isSpace)

auditProbe :: AuditRules -> AuditScene -> SupportSample -> Double -> V3 -> Either AuditError ProbeReport
auditProbe rules scene sample offset point@(V3 x expectedY z) = do
  (measured, floorIssues) <- assessFloor
  let groundY = case (measured, floorIssues) of
        (Just measuredY, []) -> measuredY
        _ -> expectedY
      feet = V3 x groundY z
      headY = groundY + height
      column = StandingColumn feet headY
  unless (finite headY && headY > groundY) (Left (UnrepresentableColumn key column))
  occupancies <- foldM (addSpan column) Map.empty (solidsIn scene column)
  let clearance = foldr min height occupancies
      obstructions = map (obstruction feet) (Map.toAscList occupancies)
  pure (ProbeReport offset point feet measured clearance (floorIssues ++ obstructions))
  where
    key = sampleId sample
    target = supportId sample
    height = standingHeight rules
    tolerance = heightTolerance rules
    assessFloor = case floorAt scene target point of
      FloorMissing -> uncovered MissingTarget
      FloorNonSolid -> uncovered NonSolidTarget
      FloorOutside -> uncovered OutsideTarget
      FloorHeight actualY -> do
        let errorMetres = actualY - expectedY
        unless (finite errorMetres) (Left (InvalidFloorHeight key actualY))
        let kind = if errorMetres < 0 then FloorTooLow else FloorTooHigh
            deficit = abs errorMetres - tolerance
        pure (Just actualY, [Witness kind target (V3 x actualY z) (Deficit deficit) | deficit > 0])
    uncovered kind = pure (Nothing, [Witness kind target point Unavailable])
    addSpan (StandingColumn (V3 _ feetY _) headY) found spanValue@(SolidSpan obstacle bottom top)
      | not (validId obstacle && finite bottom && finite top && bottom <= top) =
          Left (InvalidSolidSpan key spanValue)
      | top <= feetY || bottom >= headY || gap >= height = Right found
      | otherwise = Right (Map.insertWith min obstacle gap found)
      where
        gap = max 0 (bottom - feetY)
    obstruction (V3 _ feetY _) (obstacle, gap) =
      let kind = if gap == 0 then FeetCovered else LowHeadroom
      in Witness kind obstacle (V3 x (feetY + gap) z) (Deficit (height - gap))

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

finitePoint :: V3 -> Bool
finitePoint (V3 x y z) = all finite [x, y, z]

data LocatedWitness = LocatedWitness
  { atSample :: !Key
  , atOffset :: !Double
  , finding :: !Witness
  } deriving (Eq, Show)

data AuditChange
  = Introduced !LocatedWitness
  | Resolved !LocatedWitness
  | Improved !LocatedWitness !LocatedWitness
  | Worsened !LocatedWitness !LocatedWitness
  | Unchanged !LocatedWitness !LocatedWitness
  deriving (Eq, Show)

-- | Compare reports from the same request by sample, offset, part and role.
-- A given obstacle is matched even when it changes from low headroom to
-- covering the feet. A matching witness may move while keeping its severity.
compareReports :: AuditReport -> AuditReport -> [AuditChange]
compareReports before after = Map.elems $
  Map.mergeWithKey both (Map.map Resolved) (Map.map Introduced)
    (byLocation before) (byLocation after)
  where
    both _ old new = Just (compareWitness old new)
    byLocation report = Map.fromList
      [ ((key, offset, witnessPart witness, obstructs witness), LocatedWitness key offset witness)
      | sample <- samples report
      , let key = sampleId (reportedSample sample)
      , probe <- probes sample
      , let offset = probeOffset probe
      , witness <- witnesses probe
      ]
    obstructs witness = witnessIssue witness `elem` [FeetCovered, LowHeadroom]
    compareWitness old new = case compare (severity (finding new)) (severity (finding old)) of
      LT -> Improved old new
      GT -> Worsened old new
      EQ -> Unchanged old new

type Fields = [(String, J)]

data Request = Request !AuditRules ![SupportSample] !(Maybe [Edit]) !(Maybe String)

-- | Read an audit request and optionally evaluate its edits as a proposal.
auditJson :: Build -> J -> Either String J
auditJson build json = do
  Request rules requested edits revision <- parseRequest json
  checkRevision build revision
  case edits of
    Nothing -> do
      before <- runAudit rules requested build
      pure (Obj (revisionField build : reportFields before))
    Just proposed -> do
      next <- first (intercalate "\n") (Compile.apply build proposed)
      runComparison rules requested build next

-- | Compare two compiled worlds using the same sample request.
auditDiffJson :: Build -> Build -> J -> Either String J
auditDiffJson before after json = do
  Request rules requested edits revision <- parseRequest json
  unless (edits == Nothing) (Left "edits are only supported when auditing one world")
  checkRevision before revision
  runComparison rules requested before after

checkRevision :: Build -> Maybe String -> Either String ()
checkRevision build expected =
  unless (maybe True (== Compile.revision build) expected) (Left "audit revision does not match the world")

runAudit :: AuditRules -> [SupportSample] -> Build -> Either String AuditReport
runAudit rules requested build = first auditErrorText (audit rules (buildScene build) requested)

runComparison :: AuditRules -> [SupportSample] -> Build -> Build -> Either String J
runComparison rules requested before after = do
  old <- runAudit rules requested before
  new <- runAudit rules requested after
  pure $ Obj (revisionField before : reportFields old ++
    [ ("newRevision", Str (Compile.revision after))
    , ("after", Obj (reportFields new))
    , ("changes", changesJson (compareReports old new))
    ])

revisionField :: Build -> (String, J)
revisionField build = ("revision", Str (Compile.revision build))

parseRequest :: J -> Either String Request
parseRequest json = do
  fields <- checkedFields ["standingHeight", "heightTolerance", "samples", "edits", "revision"] json
  height <- optional fields "standingHeight" number
  tolerance <- optional fields "heightTolerance" number
  requested <- required fields "samples" (items readSample)
  edits <- optional fields "edits" (items parseEdit)
  revision <- optional fields "revision" string
  let rules = AuditRules (maybe (standingHeight defaultAuditRules) id height)
                        (maybe (heightTolerance defaultAuditRules) id tolerance)
  pure (Request rules requested edits revision)
  where
    readSample value = do
      fields <- checkedFields ["id", "part", "at", "crossSection"] value
      SupportSample <$> required fields "id" string
                    <*> required fields "part" string
                    <*> required fields "at" parseVec
                    <*> optional fields "crossSection" readSection
    readSection value = do
      fields <- checkedFields ["yaw", "halfWidth", "steps"] value
      CrossSection <$> required fields "yaw" number
                   <*> required fields "halfWidth" number
                   <*> (maybe 1 id <$> optional fields "steps" wholeCount)

checkedFields :: [String] -> J -> Either String Fields
checkedFields allowed (Obj fields) = do
  case [key | (key, _) <- fields, key `notElem` allowed] of
    key : _ -> Left ("unknown audit field " ++ show key)
    [] -> pure ()
  unless (length fields == Set.size (Set.fromList (map fst fields))) (Left "duplicate audit field")
  pure fields
checkedFields _ _ = Left "expected an audit object"

required :: Fields -> String -> (J -> Either String a) -> Either String a
required fields key readValue = do
  value <- optional fields key readValue
  maybe (Left ("missing field " ++ show key)) Right value

optional :: Fields -> String -> (J -> Either String a) -> Either String (Maybe a)
optional fields key readValue =
  traverse (first (\reason -> key ++ ": " ++ reason) . readValue) (lookup key fields)

items :: (J -> Either String a) -> J -> Either String [a]
items readValue (Arr values) = traverse readItem (zip [0 :: Int ..] values)
  where
    readItem (i, value) = first (\reason -> "item " ++ show i ++ ": " ++ reason) (readValue value)
items _ _ = Left "expected an array"

number :: J -> Either String Double
number (Num value) | finite value = Right value
number _ = Left "expected a finite number"

string :: J -> Either String String
string (Str value) = Right value
string _ = Left "expected a string"

wholeCount :: J -> Either String Int
wholeCount value = do
  amount <- number value
  let (whole, remainder) = properFraction amount :: (Integer, Double)
  if remainder == 0 && whole >= 1 && whole <= toInteger maxAuditProbes
    then Right (fromInteger whole)
    else Left "expected a positive whole step count within the probe budget"

reportFields :: AuditReport -> Fields
reportFields report =
  [ ("passed", Boolean (passed report))
  , ("witnessCount", intJson (sum [length (witnesses probe) | sample <- samples report, probe <- probes sample]))
  , ("samples", Arr (map sampleJson (samples report)))
  ]
  where
    sampleJson result =
      let sample = reportedSample result
      in Obj
        [ ("id", Str (sampleId sample))
        , ("part", Str (supportId sample))
        , ("at", vecJson (intendedFeet sample))
        , ("passed", Boolean (all (null . witnesses) (probes result)))
        , ("probes", Arr (map probeJson (probes result)))
        ]
    probeJson probe = Obj
      [ ("offset", Num (probeOffset probe))
      , ("at", vecJson (probeAt probe))
      , ("standingAt", vecJson (standingFeet probe))
      , ("actualTop", maybe Null Num (actualTop probe))
      , ("headroom", Num (headroom probe))
      , ("witnesses", Arr (map (Obj . witnessFields) (witnesses probe)))
      ]

witnessFields :: Witness -> Fields
witnessFields witness =
  [ ("kind", Str (issueName (witnessIssue witness)))
  , ("part", Str (witnessPart witness))
  , ("at", vecJson (witnessAt witness))
  , ("severity", case severity witness of
        Unavailable -> Str "unavailable"
        Deficit metres -> Num metres)
  ]

issueName :: Issue -> String
issueName kind = case kind of
  MissingTarget -> "missing-target"
  NonSolidTarget -> "non-solid-target"
  OutsideTarget -> "outside-target"
  FloorTooLow -> "floor-too-low"
  FloorTooHigh -> "floor-too-high"
  FeetCovered -> "feet-covered"
  LowHeadroom -> "low-headroom"

changesJson :: [AuditChange] -> J
changesJson changes = Obj
  [ ("introduced", Arr [locatedJson current | Introduced current <- changes])
  , ("resolved", Arr [locatedJson old | Resolved old <- changes])
  , ("improved", Arr [pair old current | Improved old current <- changes])
  , ("worsened", Arr [pair old current | Worsened old current <- changes])
  , ("unchanged", Arr [pair old current | Unchanged old current <- changes])
  ]
  where
    pair old current = Obj [("before", locatedJson old), ("after", locatedJson current)]
    locatedJson located = Obj $
      [ ("sample", Str (atSample located)), ("offset", Num (atOffset located)) ]
        ++ witnessFields (finding located)

intJson :: Int -> J
intJson = Num . fromIntegral

auditErrorText :: AuditError -> String
auditErrorText problem = case problem of
  InvalidStandingHeight _ -> "standingHeight must be finite and positive"
  InvalidHeightTolerance _ -> "heightTolerance must be finite and nonnegative"
  NoSamples -> "samples must contain at least one intended position"
  ProbeBudgetExceeded -> "audit exceeds the " ++ show maxAuditProbes ++ " probe budget"
  InvalidSampleId key -> "invalid audit sample id " ++ show key
  DuplicateSampleId key -> "duplicate audit sample " ++ show key
  InvalidSupportId key -> atSampleError key "part must have a nonblank id"
  InvalidSamplePoint key _ -> atSampleError key "the probe is outside finite coordinates"
  InvalidCrossSection key _ -> atSampleError key "invalid crossSection"
  InvalidFloorHeight key _ -> atSampleError key "floor height is not representable"
  UnrepresentableColumn key _ -> atSampleError key "standing height is not representable at this position"
  InvalidSolidSpan key _ -> atSampleError key "scene returned an invalid occupied interval"
  where
    atSampleError key message = "sample " ++ show key ++ ": " ++ message
