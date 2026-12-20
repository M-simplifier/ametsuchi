# Keep a view while editing a world

You can replay a camera path through several versions of a world and keep the versions that preserve its view. You can also keep the world fixed and look for another way to see the same landmark. `Ametsuchi.Observe` uses the same named checks in both directions.

## Trace a path through the geometry

Compile an editable `World` using `Ametsuchi.Compile.compile`, then pass its `parts` to `traceSight`. A path is a list of `TimedEye` values in strictly increasing time order. Use `sampleTrajectory` to interpolate linearly between waypoints. Its step is in seconds and its sample budget includes both endpoints.

```haskell
import Ametsuchi.Observe
import Ametsuchi.Types (Part, V3 (V3))

observeArch :: [Part] -> Either SightError SightTrace
observeArch parts = do
  eyes <- sampleTrajectory 100 0.1
    [ TimedEye 0 (V3 (-4) 1.7 0)
    , TimedEye 2 (V3 4 1.7 0)
    ]
  traceSight parts (defaultSight (SightPart "arch")) eyes
```

`SightPart` aims at the centre of the part's bounds and excludes that part from occlusion. Use `SightPoint` for a specific point in space. The default query treats solid and scenic parts as occluders. Set `occludingUses` to choose part uses and `ignoredParts` to exempt individual part IDs.

Inspect `sightSamples` to see the first blocker on each closed line segment. A blocker carries the part ID, its source node ID, and the fraction from eye to target. A sample with no blocker is clear. `sightWindows` gives the first and last timestamps of each consecutive run of clear samples. A single clear sample has equal endpoints. These windows measure visibility at the supplied timestamps. To test a shorter glimpse, add relevant waypoints or reduce the step.

## Search worlds or routes

The following check records the original world and route's sampled windows as its reference. It can be applied to new geometry under the same route or to new routes through one world.

```haskell
import Ametsuchi.Observe
import Ametsuchi.Types (Part)

keepArch :: [Part] -> [TimedEye] -> Check [Part] [TimedEye]
keepArch original path = preserve measurement original path
  where
    query = defaultSight (SightPart "arch")
    measurement = Observation "Arch visibility windows" $ \parts eyes ->
      either (Left . show) (Right . sightWindows) (traceSight parts query eyes)
```

- `searchWorlds 40 [keepArch original path] path alternatives` tries the first 40 candidate worlds with the original camera path.
- `searchInputs 40 [keepArch original path] edited candidatePaths` tries up to 40 paths through the edited world.
- `findSightRoutes 40 query edited candidatePaths` asks a looser question. It finds routes with at least one clear sample using a shared spatial index.

Use `expect` to supply an observation target directly. `expectBy` and `preserveBy` accept a comparison that receives the fixed target first and the candidate measurement second. A numerical tolerance measures each candidate against that same reference. Several checks can combine independent observations, including ones supplied by your own simulation.

Every evaluated candidate has a witness with its world, input, and check results. `replay` reruns the checks on that pair. A known failure rejects the candidate. A candidate whose remaining results are unknown stays unresolved. `BudgetReached` marks an unfinished search even when some candidates already match. `NoMatch` means the supplied domain was exhausted and every candidate was rejected. For a nonempty domain, `conflictingChecks` gives one set of checks sufficient to reject every candidate. Removing a check from that set leaves at least one candidate without a known failure under the reduced set.

## Fit an alley to a train window

`Ametsuchi.Observe.Street` models a train passing a street that can block the view of a distant lamp. The eye and lamp are both at 6 m above ground. The aperture is in a single vertical plane, and the wall edges count as blocked. The example uses rational arithmetic to find the open time interval and to check the width available to a centred 3 m cart with 25 cm of space on each side.

| Layout | Visible time in seconds | Ground width | Upper opening | Cart clears |
| --- | --- | ---: | ---: | --- |
| Original row | (3.5, 4.5) | 4 m | 4 m | Yes |
| Row moved 20 m away from the track | (1, 3) | 4 m | 4 m | Yes |
| Recentered, narrower alley | (3.5, 4.5) | 2 m | 2 m | No |
| Recentered, upper storeys project 1 m on each side | (3.5, 4.5) | 4 m | 2 m | Yes |

`solveStreet 104 referenceGoal` checks the full catalogue of 104 options for the relocated row. Three preserve the original lamp window, and one also fits the cart. A `StreetGoal` can ask for different times or leave either condition free.

Use `fitStreetWindow` to solve for the alley centre and overhang at a specified depth and ground width. For example, the following solution begins at 3.8 s, ends at 4.7 s and uses a 4 m ground opening 40 m from the track.

```haskell
import Ametsuchi.Observe.Street
import Ametsuchi.Types (World)
import Data.Ratio ((%))

preview :: Either String World
preview = do
  desired <- mkLampWindow (19 % 5) (47 % 10)
  let train = trialTrain baselineTrial
  street <- either (Left . show) Right (fitStreetWindow train desired 40 4)
  pure (streetWorld street)
```

`streetWorld` exports an editable source world with a parent node named `row` and a target part named `signal-lamp`. Use `worldJson` from `Ametsuchi.Codec` and `encode` from `Ametsuchi.Json` to write it as world JSON. The preview has finite-thickness solids. Compile and trace those solids to inspect their own sampled windows after an edit.
