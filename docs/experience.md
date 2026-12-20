# Find and replay a view from the command line

The street sample starts with a view of a distant lamp between two buildings. Move the buildings 20 m farther from the track and the train goes past the opening too early. The sample asks how to recover the view while keeping an alley wide enough for a cart.

```text
ametsuchi solve
ametsuchi baseline street.json
ametsuchi witness 0 street-fitted.json
ametsuchi trace street.json examples/trace.json
ametsuchi search street.json examples/search.json
```

`solve` tests 104 layouts. Three preserve the reference lamp window, and one of those also clears the cart. `baseline` writes the original street world. `witness 0` writes the first joint match from the default search, with the row moved back and upper storeys projecting into the alley.

## Change the exact design target

```text
ametsuchi solve --window 3.8 47/10 --fit 40 4
```

This fits a 4 m alley 40 m from the track to a view beginning at 3.8 s and ending at 4.7 s. The solver uses a thin vertical plane for its exact observation. The JSON report expresses exact dimensions and times as strings such as `"19/5"`. `timingAlternatives` describes candidates that satisfy the requested window, and `matches` carries the editable `world` for each candidate that also satisfies the cart condition.

| Solve option | Meaning |
| --- | --- |
| `--window START END` | Set the open lamp window in seconds |
| `--any-window` | Leave the lamp window free |
| `--cart clear`, `--cart blocked`, `--cart any` | Require cart clearance, blockage, or either |
| `--train TIME X SPEED` | Set the train's X position at a reference time and its signed speed in m/s |
| `--cart-size WIDTH HEIGHT MARGIN` | Set the cart's dimensions and margin on each side in metres |
| `--budget N` | Evaluate up to N layouts |
| `--fit DEPTH WIDTH` | Fit the requested window at a given depth and ground width |

Times, distances, and speeds accept integers, decimals, and fractions. The default train passes X = 0 at 4 s and moves at 6 m/s. The default cart is 3 m wide and high, with a 0.25 m margin on each side. The exact model and the compiled world preview use the same alley dimensions. [Observation library guide](observe.md)

## Measure the visibility of the editable geometry

`trace WORLD REQUEST.json` measures visibility through the compiled shapes. The checked-in request samples the original train path every 0.25 s from 3 s to 5 s. It finds clear samples from 3.75 s through 4.25 s. Each sample includes the camera position, target position, and the first blocker's part ID, source node ID, and hit fraction when blocked. [Example trace request](../examples/trace.json)

| Trace request field | Meaning |
| --- | --- |
| `target` | `{"part":"signal-lamp"}` aims at the centre of that part. `{"point":[12,6,60]}` aims at a point in metres. |
| `path` | At least one `{"time":4,"at":[0,6,0]}` entry. Times are strictly increasing. |
| `step` | Optional interpolation step in seconds. Without it, the supplied positions are the samples. |
| `sampleBudget` | Maximum sample count, including endpoints. The default is 4096. |
| `occluders` | Part uses that block sight. The default is `["solid","scenic"]`. Accepts `solid`, `scenic`, and `trigger`. |
| `ignore` | Optional list of part IDs to exempt. The target part is exempt by default. |

Each sampled window contains the first and last clear samples of a contiguous run. A shorter step can reveal a window hidden between two samples. The exact planar times from `solve` use an idealised wall. Use the sampled results when deciding how the actual preview's parts look along a path.

## Compare proposed edits and replay a match

`search WORLD REQUEST.json` applies each candidate batch to the loaded world and traces its geometry with the reference route and every additional route. The sample tries six combinations. The `shift-row-and-fit` edits with the `reference` route preserve the requested view. Removing the lamp leaves its observations unresolved because the target part is absent. [Example search request](../examples/search.json)

| Search request field | Meaning |
| --- | --- |
| `probe` | A trace request. Its path is the route named `reference`. |
| `candidates` | Ordered array of `{"id":"name","edits":[...]}` batches. Each edit uses the ordinary world edit format. |
| `routes` | Optional array of `{"id":"name","path":[...]}`. These paths use the probe's sampling options. |
| `constraints` | Observation checks listed below. The default preserves the sampled windows. |
| `budget` | Maximum number of candidate and route pairs to evaluate. The default is 100. |
| `includeWorlds` | Set to `true` to include the full edited `world` in each match. The default is `false`. |

Candidate IDs must be unique. Route IDs must be unique and `reference` is reserved. Search visits batches in request order, trying the reference route first within each batch. The report has `matches`, `rejected`, and `unresolved` witnesses, with `progress` indicating whether the budget covered all pairs. For an exhaustive conflict, `conflicts` names a set of checks sufficient to reject every pair. [World edit format](format.md)

| Constraint | What passes |
| --- | --- |
| `{"kind":"preserve-windows"}` | The candidate has the same sampled visibility windows as the reference path through the loaded world. |
| `{"kind":"visible-at","time":4}` | The target is clear at the specified sample. |
| `{"kind":"blocked-at","time":3}` | Any part occludes the target at the specified sample. |
| `{"kind":"blocked-at","time":3,"part":"west-upper"}` | The specified part is the first blocker along the segment. |

For time-specific checks, include the requested time as a waypoint if interpolation would skip it. An unavailable sample or unbuildable edit batch yields an unknown result for the affected checks.

Every witness contains the edit batch, check results, and a `replay` request with the exact eye samples used. With `includeWorlds` enabled, the following PowerShell commands save the first match and rerun its replay.

```powershell
$report = ametsuchi search street.json examples/search.json | ConvertFrom-Json
$match = $report.matches[0]
$match.world | ConvertTo-Json -Depth 20 | Set-Content -Encoding utf8 street-match.json
$match.replay | ConvertTo-Json -Depth 20 | Set-Content -Encoding utf8 street-replay.json
ametsuchi trace street-match.json street-replay.json
```
