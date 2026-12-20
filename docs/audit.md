# Checking walking surfaces

Place a named sample where someone should be able to stand. An audit checks the intended floor and the space from the feet to the head. It identifies the part responsible for each failure and gives its world-space position.

```sh
ametsuchi audit examples/harbour.json examples/audit.json
```

The example checks the quay, stair treads and two bridges. It also evaluates a proposal that moves a bollard into the centre of the quay sample and repaints a distant pennant. Look at `changes.introduced` for the new blockage. The proposal is evaluated in memory.

## Place the samples

```json
{
  "standingHeight": 1.8,
  "heightTolerance": 0.03,
  "samples": [
    {
      "id": "lower-stair",
      "part": "step1",
      "at": [-3, 1.405, 0.1],
      "crossSection": {"yaw": 0, "halfWidth": 0.55, "steps": 2}
    }
  ]
}
```

- `id` uniquely names a sample in this request. `part` names the compiled support, such as `pier/deck` for a generated deck.
- `at` is the intended foot position in metres, with Y up. Choose the Y the route should have here and place samples where the support, level or overhead changes.
- `standingHeight` is the required clear height in metres and defaults to 1.8. `heightTolerance` allows the measured floor to differ above or below the intended Y and defaults to 0.03 m.
- `crossSection` tests the centre and `steps` positions on each side, equally spaced through `halfWidth` metres. `steps` defaults to 1. Positive offsets point along local +X at the given `yaw` in radians. At yaw zero the section follows world X. Every offset in a section uses the sample's intended Y. Use separate samples to specify a slope across the section.
- Optional `revision` pins the request to a compiled source revision. Optional `edits` uses the source edit array. All edits are applied to one proposed world before comparison.

A request must have at least one sample and may contain up to 4,096 probes, including the centre of each cross section. The audit measures vertical columns at those probes. Add samples at transitions or between existing probes to check those locations.

## Read the result

`passed` is true when the report has no witnesses. Each entry in `samples` includes its own `passed` flag and its `probes`. A probe records its original `at` and lateral `offset`, the measured `actualTop` if available, its `standingAt` point, and the `headroom` there. When the support top agrees within tolerance, `standingAt` uses that top. A missing, non-solid, missed or out-of-tolerance floor leaves `standingAt` at the intended position.

`headroom` stops at the first occupied height and is capped at the requested `standingHeight`. Occupancy that ends at the feet leaves the column clear, so coplanar floor seams are allowed. A solid that extends above the feet and starts at or below them covers the feet. A ceiling precisely at the required head height supplies the requested clearance. Scenic and trigger parts do not occupy standing space.

| Witness kind | Part and location | Severity |
| --- | --- | --- |
| `missing-target`, `non-solid-target`, `outside-target` | Intended part at the intended feet. A hidden part is missing. An outside target has no top at the probe's X and Z. | `"unavailable"` |
| `floor-too-low`, `floor-too-high` | Intended part at its measured top. | Metres by which the absolute height difference exceeds the tolerance. |
| `feet-covered` | Obstructing part at the standing feet. | All the requested clearance is missing. A 1.8 m standing height gives a severity of 1.8. |
| `low-headroom` | Obstructing part at its first contact above the feet. | Metres missing from the requested clearance. |

With proposed edits, the top-level report describes the original world. `after` contains the proposed report and `newRevision` identifies that compiled world. `changes` lists `introduced`, `resolved`, `improved`, `worsened` and `unchanged` witnesses. Matching uses the sample ID, its lateral offset, the part and its role in the finding. A ceiling lowered to the feet can therefore worsen the same obstruction. An unavailable floor ranks above a measurable deficit. An unrelated edit can change the revision while leaving the findings identical.

To compare two world files, run `ametsuchi audit ORIGINAL.json REQUEST.json REVISED.json` with a request that omits `edits`.

## Supply floor and solid queries from Haskell

`audit defaultAuditRules (buildScene build) samples` uses a compiled world. To sample an existing route, use its frames to choose the intended positions and headings. The frame's horizontal forward components give the sample yaw as `atan2 forwardX forwardZ`.

For a continuous heightfield or the game's own collision world, build an `AuditScene`. Its `floorAt` returns the named support status at the probe. For a cave or stacked floors it receives the intended Y to help select the correct floor. Its `solidsIn` returns the occupied Y intervals at the requested column's X and Z. Intervals can extend past the requested limits and the same terrain ID can appear in both a floor interval and an overhang.

```haskell
import Ametsuchi.Audit
import Ametsuchi.Types (V3 (..))

hillside :: AuditScene
hillside = AuditScene floorQuery solidQuery
  where
    surfaceHeight x z = 0.1 * sin x + 0.02 * z
    floorQuery key (V3 x _ z)
      | key == "hillside" = FloorHeight (surfaceHeight x z)
      | otherwise = FloorMissing
    solidQuery (StandingColumn (V3 x _ z) _) =
      [SolidSpan "hillside" (-5) (surfaceHeight x z)]
```

With `Ametsuchi.Landform.columnSurfaces`, use the exit from solid for the floor and assemble occupied intervals from the terrain's crossings. Use a vertical sampling step small enough to observe the floors and ceilings your design relies on. The audit validates that source heights are finite and that each occupied interval is ordered.

Use `compareReports` on two typed reports made from the same samples, or `auditDiffJson before after request` on two compiled builds. The two-build form takes a request without `edits`.
