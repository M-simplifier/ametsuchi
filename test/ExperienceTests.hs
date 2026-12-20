module ExperienceTests (tests) where

import Ametsuchi.Codec (parseWorld, worldJson)
import qualified Ametsuchi.Compile as Compile
import Ametsuchi.Compile (Build)
import Ametsuchi.Json (J (..), decode, encode)
import Control.Monad (unless)
import Data.Either (isLeft)
import qualified Experience

tests :: IO ()
tests = do
  solveTests
  build <- right "compile the CLI baseline" (Compile.compile Experience.baseline)
  traceTests build
  searchTests build

solveTests :: IO ()
solveTests = do
  normal <- right "solve the street catalogue" (Experience.solve [])
  check "the default solve presents 104 layouts, 3 timing matches, and 1 joint match" $
    property "evaluated" normal == Just (Num 104)
    && property "timingMatches" normal == Just (Num 3)
    && property "jointMatches" normal == Just (Num 1)
    && property "progress" normal == Just (Str "exhaustive")
  solution <- sole "default solution" (property "matches" normal)
  exported <- right "export witness zero" (Experience.witness 0)
  check "witness zero is the editable world from the joint solution" $
    property "world" solution == Just (worldJson exported)
    && isLeft (Experience.witness 1) && isLeft (Experience.witness (-1))

  exact <- right "fit arbitrary exact times" (Experience.solve ["--window", "3.8", "47/10", "--fit", "40", "4"])
  fitted <- sole "continuous solution" (property "matches" exact)
  exactObservation <- present "continuous observation" (property "observation" fitted)
  check "decimal and fraction arguments retain exact rational values" $
    property "window" exactObservation == Just (Obj [("start", Str "19/5"), ("end", Str "47/10")])

  changedTrip <- right "solve another train and cart input" $
    Experience.solve ["--train", "4", "-12", "12", "--cart-size", "3", "3", "1/4"]
  altered <- sole "changed trip solution" (property "matches" changedTrip)
  layout <- present "changed trip layout" (property "layout" altered)
  check "train and cart flags reach the evaluator" (property "centre" layout == Just (Str "4"))
  check "an invalid fraction or an incomplete option fails explicitly" $
    isLeft (Experience.solve ["--window", "0", "1/0"])
    && isLeft (Experience.solve ["--budget"])
    && isLeft (Experience.solve ["--fit", "40", "4", "--any-window"])

traceTests :: Build -> IO ()
traceTests build = do
  result <- right "trace the baseline through actual geometry" (Experience.trace build probe)
  check "the example reports sampled rather than analytic endpoints" $
    property "windows" result == Just (Arr [Obj [("start", Num 3.75), ("end", Num 4.25)]])
  samples <- array "timed samples" (property "samples" result)
  check "the first sample names a blocker and the middle sample is visible" $
    case samples of
      first : _ -> (property "blocker" first >>= property "part") == Just (Str "west-upper")
        && any (\sample -> property "time" sample == Just (Num 4) && property "visible" sample == Just (Boolean True)) samples
      _ -> False
  check "trace rejects unknown, duplicate, or malformed inputs" $
    isLeft (Experience.trace build (add "unexpected" (Num 1) probe))
    && isLeft (Experience.trace build (add "target" (Obj [("point", vector 0 6 60)]) probe))
    && isLeft (Experience.trace build (replace "path" (Arr (reverse (eyes 6))) probe))
    && isLeft (Experience.trace build (replace "sampleBudget" (Num 2) probe))
  let pointQuery = replace "target" (Obj [("point", vector 0 6 15)]) probe
  open <- right "trace to a free point" (Experience.trace build pointQuery)
  check "a world point is usable as a direct sight target" $
    property "windows" open == Just (Arr [Obj [("start", Num 3), ("end", Num 5)]])

searchTests :: Build -> IO ()
searchTests build = do
  result <- right "search two paths across three edit batches" (Experience.search build request)
  found <- sole "joint search match" (property "matches" result)
  rejected <- array "rejected pairs" (property "rejected" result)
  unknown <- array "unresolved pairs" (property "unresolved" result)
  check "search applies each batch to the same source and tries both paths" $
    property "evaluated" result == Just (Num 6)
    && property "candidate" found == Just (Str "unchanged")
    && property "route" found == Just (Str "reference")
    && length rejected == 3 && map (property "candidate") unknown == replicate 2 (Just (Str "missing"))
  worldValue <- present "witness source JSON" (property "world" found)
  world <- roundtrip worldValue >>= right "parse candidate world" . parseWorld
  trialBuild <- right "compile candidate world after saving" (Compile.compile world)
  replay <- present "witness replay JSON" (property "replay" found) >>= roundtrip
  again <- right "replay the search witness through the trace command" (Experience.trace trialBuild replay)
  check "the serialized witness reproduces the revision and sampled windows" $
    property "revision" again == property "revision" found
    && property "windows" again == (property "result" found >>= property "windows")

  limited <- right "budgeted search" (Experience.search build (replace "budget" (Num 1) request))
  check "a smaller budget leaves later pairs untested" $
    property "evaluated" limited == Just (Num 1)
    && property "progress" limited == Just (Str "budget-reached")
    && property "outcome" limited == Just (Str "undetermined")
  conflict <- right "exhaust two inconsistent constraints" $ Experience.search build (Obj
    [ ("probe", probe), ("candidates", Arr (take 2 edits))
    , ("constraints", Arr [rule "visible-at" 4, rule "blocked-at" 4])
    ])
  conflicts <- array "checks in the exhausted conflict" (property "conflicts" conflict)
  check "a complete conflict names both inconsistent observations" $
    property "outcome" conflict == Just (Str "no-match")
    && map (property "name") conflicts == [Just (Str "Visibility at 4.0 s"), Just (Str "Occlusion at 4.0 s")]
  absent <- right "query an unobserved time" (Experience.search build (replace "constraints" (Arr [rule "visible-at" 3.12]) request))
  check "an unsampled time remains unresolved" (property "outcome" absent == Just (Str "undetermined"))
  check "search rejects an alternative route with the reserved ID" $
    isLeft (Experience.search build (replace "routes" (Arr [route "reference" 16]) request))

probe :: J
probe = Obj
  [ ("target", Obj [("part", Str "signal-lamp")])
  , ("path", Arr (eyes 6)), ("step", Num 0.25), ("sampleBudget", Num 20)
  ]

eyes :: Double -> [J]
eyes height = [Obj [("time", Num time), ("at", vector (6 * (time - 4)) height 0)] | time <- [3, 4, 5]]

request :: J
request = Obj
  [ ("probe", probe), ("candidates", Arr edits), ("routes", Arr [route "higher" 16])
  , ("includeWorlds", Boolean True), ("budget", Num 6)
  ]

edits :: [J]
edits =
  [ batch "shifted" [Obj [("op", Str "move"), ("id", Str "row"), ("at", vector 4 0 40)]]
  , batch "unchanged" []
  , batch "missing" [Obj [("op", Str "remove"), ("id", Str "signal-lamp")]]
  ]
  where batch name batchEdits = Obj [("id", Str name), ("edits", Arr batchEdits)]

route :: String -> Double -> J
route name height = Obj [("id", Str name), ("path", Arr (eyes height))]

rule :: String -> Double -> J
rule name time = Obj [("kind", Str name), ("time", Num time)]

vector :: Double -> Double -> Double -> J
vector x y z = Arr (map Num [x, y, z])

replace :: String -> J -> J -> J
replace key value (Obj fields) = Obj ((key, value) : filter ((/= key) . fst) fields)
replace _ _ value = value

add :: String -> J -> J -> J
add key value (Obj fields) = Obj ((key, value) : fields)
add _ _ value = value

property :: String -> J -> Maybe J
property key (Obj fields) = lookup key fields
property _ _ = Nothing

sole :: String -> Maybe J -> IO J
sole _ (Just (Arr [value])) = pure value
sole name _ = ioError (userError (name ++ " should contain one item"))

array :: String -> Maybe J -> IO [J]
array _ (Just (Arr values)) = pure values
array name _ = ioError (userError (name ++ " should be an array"))

present :: String -> Maybe J -> IO J
present name = maybe (ioError (userError (name ++ " is missing"))) pure

right :: Show problem => String -> Either problem value -> IO value
right name = either (ioError . userError . (\problem -> name ++ " (" ++ show problem ++ ")")) pure

roundtrip :: J -> IO J
roundtrip = right "round-trip JSON" . decode . encode

check :: String -> Bool -> IO ()
check name holds = unless holds (ioError (userError name))
