module AuditTests (tests) where

import Ametsuchi.Audit
import Ametsuchi.Codec (editJson, vecJson)
import qualified Ametsuchi.Compile as Compile
import Ametsuchi.Json (J (..))
import Ametsuchi.Types
import Control.Monad (unless)

tests :: IO ()
tests = do
  build <- right (Compile.compile fixture)
  measuredClearance build
  missingAndInvalid build
  compareEdits build
  customTerrain
  jsonContract build

measuredClearance :: Compile.Build -> IO ()
measuredClearance build = do
  report <- inspect build [deckSample]
  case samples report of
    [SampleReport _ [left, centre, rightSide]] -> do
      check "lateral positions follow section yaw" (map probeOffset [left, centre, rightSide] == [-1, 0, 1])
      check "all three floor heights" (all ((== Just 0) . actualTop) [left, centre, rightSide])
      check "side obstruction starts immediately above the floor" (headroom left == 0)
      checkIssues "feet coverage" [(FeetCovered, "crate")] left
      check "centre ignores coplanar contact, non-solids, the sphere AABB corner and an exact head height"
        (headroom centre == 1.8 && null (witnesses centre))
      check "low headroom is measured from actual ceiling contact" (headroom rightSide == 1.25)
      checkIssues "low headroom" [(LowHeadroom, "canopy")] rightSide
      case witnesses rightSide of
        [Witness _ _ point (Deficit shortage)] ->
          check "headroom witness includes contact and deficit" (point == V3 1 1.25 0 && approximate shortage 0.55)
        _ -> fail "expected one measurable headroom witness"
    _ -> fail "expected one cross section with three probes"
  check "obstructions fail the audit" (not (passed report))
  adjusted <- inspect build [deckSample { intendedFeet = V3 1 (-0.02) 0, crossSection = Nothing }]
  case samples adjusted of
    [SampleReport _ [probe]] ->
      check "a permitted floor mismatch changes the standing elevation"
        (standingFeet probe == V3 1 0 0 && headroom probe == 1.25)
    _ -> fail "expected one probe at the adjusted floor"
  rotated <- inspect build [deckSample { crossSection = Just (CrossSection (pi / 2) 1 1) }]
  check "turning the section can clear both side obstructions" (passed rotated)

missingAndInvalid :: Compile.Build -> IO ()
missingAndInvalid build = do
  let expected key part point = SupportSample key part point Nothing
      request =
        [ expected "missing" "no-part" (V3 6 0 0)
        , expected "scenic" "arch" (V3 0 1 0)
        , expected "outside" "deck" (V3 6 0 0)
        , expected "high" "deck" (V3 0 (-0.125) 0)
        , expected "low" "deck" (V3 0 0.125 0)
        ]
      expectedIssues = [MissingTarget, NonSolidTarget, OutsideTarget, FloorTooHigh, FloorTooLow]
  report <- inspect build request
  let floorIssues =
        [ witnessIssue witness
        | sample <- samples report
        , probe <- probes sample
        , witness <- take 1 (witnesses probe)
        ]
  check "support errors are distinct" (floorIssues == expectedIssues)
  hidden <- right (Compile.apply build [Retouch (Touch "deck" (V3 0 0 0) Nothing True)])
  missing <- inspect hidden [deckSample { crossSection = Nothing }]
  check "hidden support is missing" (any ((== MissingTarget) . witnessIssue) (allWitnesses missing))
  let scene = buildScene build
  check "duplicate IDs rejected"
    (audit defaultAuditRules scene [deckSample, deckSample] == Left (DuplicateSampleId "walk"))
  check "empty audit rejected" (audit defaultAuditRules scene [] == Left NoSamples)
  check "infinite column height rejected"
    (case audit (AuditRules (1 / 0) 0.03) scene [deckSample] of
        Left (InvalidStandingHeight _) -> True
        _ -> False)
  check "probe budget is checked before allocating a cross section"
    (audit defaultAuditRules scene [deckSample { crossSection = Just (CrossSection 0 1 maxBound) }]
      == Left ProbeBudgetExceeded)

compareEdits :: Compile.Build -> IO ()
compareEdits build = do
  old <- inspect build [deckSample]
  after <- right (Compile.apply build proposal)
  new <- inspect after [deckSample]
  let changes = compareReports old new
  check "new centre obstacle introduced"
    ([witnessPart (finding witness) | Introduced witness <- changes] == ["new-crate"])
  check "old crate resolved"
    ([witnessPart (finding witness) | Resolved witness <- changes] == ["crate"])
  check "moving the same canopy is an improvement"
    ([(witnessPart (finding first), witnessPart (finding final)) | Improved first final <- changes]
      == [("canopy", "canopy")])
  let unrelated = Move "far" (Pose (V3 20 20 20) 0)
  elsewhere <- right (Compile.apply build [unrelated])
  still <- inspect elsewhere [deckSample]
  check "unrelated edit changes revision while preserving the audit"
    (Compile.revision elsewhere /= Compile.revision build && old == still)
  lowered <- right (Compile.apply build [Move "canopy" (Pose (V3 1 (-0.05) 0) 0)])
  obstructed <- inspect lowered [deckSample]
  check "moving the canopy down to the feet is a worsening of the same obstacle"
    ([(witnessIssue (finding first), witnessIssue (finding final))
      | Worsened first final <- compareReports old obstructed] == [(LowHeadroom, FeetCovered)])

customTerrain :: IO ()
customTerrain = do
  let terrainHeight x = 0.1 * x * x
      floorQuery key (V3 x _ _)
        | key == "hillside" = FloorHeight (terrainHeight x)
        | otherwise = FloorMissing
      solidQuery (StandingColumn (V3 x _ _) _) =
        let height = terrainHeight x
        in SolidSpan "hillside" (-2) height
          : [SolidSpan "hillside" (height + 1.4) (height + 2) | x < 0]
      scene = AuditScene floorQuery solidQuery
      request = deckSample { supportId = "hillside", crossSection = Just (CrossSection 0 0.5 1) }
  report <- right (audit defaultAuditRules scene [request])
  case allWitnesses report of
    [Witness LowHeadroom "hillside" (V3 x ceilingY _) (Deficit shortage)] ->
      check "a terrain ceiling can obstruct its own measured floor"
        (x == -0.5 && approximate ceilingY 1.425 && approximate shortage 0.4)
    _ -> fail "expected an obstruction only at the overhung side of the terrain"

jsonContract :: Compile.Build -> IO ()
jsonContract build = do
  let baseRequest =
        [ ("samples", Arr
             [Obj [("id", Str "middle"), ("part", Str "deck"), ("at", vecJson (V3 0 0 0))]])
        , ("revision", Str (Compile.revision build))
        ]
  baseline <- right (auditJson build (Obj baseRequest))
  check "baseline JSON contains the verdict" (field "passed" baseline == Just (Boolean True))
  compared <- right (auditJson build (Obj (("edits", Arr (map editJson proposal)) : baseRequest)))
  after <- right (Compile.apply build proposal)
  comparedDirect <- right (auditDiffJson build after (Obj baseRequest))
  check "edit proposals and explicit world comparisons agree" (compared == comparedDirect)
  check "the proposed world verdict sees the new blocker"
    ((field "after" compared >>= field "passed") == Just (Boolean False))
  let duplicate = Obj [("samples", Arr []), ("samples", Arr [])]
  check "public J input rejects duplicate JSON fields" (isLeft (auditJson build duplicate))
  let stale = Obj [("samples", Arr []), ("revision", Str "old")]
  check "stale revision rejected" (auditJson build stale == Left "audit revision does not match the world")

fixture :: World
fixture = World 12
  [ box "deck" (V3 0 (-0.5) 0) (V3 4 0.5 4) Solid
  , box "seam" (V3 0 (-0.25) 0) (V3 0.5 0.25 0.5) Solid
  , box "crate" (V3 (-1) (-0.1) 0) (V3 0.3 0.5 0.3) Solid
  , box "canopy" (V3 1 1.25 0) (V3 0.3 0.3 0.3) Solid
  , box "at-head" (V3 0 1.8 0) (V3 0.3 0.3 0.3) Solid
  , box "arch" (V3 0 0.4 0) (V3 0.5 0.5 0.5) Scenic
  , box "trigger" (V3 0 0 0) (V3 0.5 0.5 0.5) Trigger
  , Node "near-sphere" Nothing (Pose (V3 0.3 0 0.3) 0) (Primitive (Ball 0.35)) "#4488cc" Solid []
  , box "far" (V3 8 8 8) (V3 1 1 1) Solid
  ] []

box :: Key -> V3 -> V3 -> Use -> Node
box key point dimensions use = Node key Nothing (Pose point 0) (Primitive (Block dimensions)) "#998877" use []

deckSample :: SupportSample
deckSample = SupportSample "walk" "deck" (V3 0 0 0) (Just (CrossSection 0 1 1))

proposal :: [Edit]
proposal =
  [ Remove "crate"
  , Move "canopy" (Pose (V3 1 1.7 0) 0)
  , Put (box "new-crate" (V3 0 0 0) (V3 0.3 0.25 0.3) Solid)
  , Move "far" (Pose (V3 20 20 20) 0)
  ]

inspect :: Compile.Build -> [SupportSample] -> IO AuditReport
inspect build = right . audit defaultAuditRules (buildScene build)

allWitnesses :: AuditReport -> [Witness]
allWitnesses report = [witness | sample <- samples report, probe <- probes sample, witness <- witnesses probe]

checkIssues :: String -> [(Issue, Key)] -> ProbeReport -> IO ()
checkIssues label expected probe =
  check label ([(witnessIssue witness, witnessPart witness) | witness <- witnesses probe] == expected)

approximate :: Double -> Double -> Bool
approximate a b = abs (a - b) < 1e-11

field :: String -> J -> Maybe J
field key (Obj fields) = lookup key fields
field _ _ = Nothing

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

isLeft :: Either e a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
