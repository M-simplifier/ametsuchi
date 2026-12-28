# Build an arcade and grow a garden

[Open the example](https://m-simplifier.github.io/ametsuchi/arcade.html?lang=en)
or open `arcade.html` next to `arcade-data.js` in the Windows ZIP.
Select **Show triangles** and switch the semicircle from 4 to 64 segments.
The ends and apex stay put. The frame and wall share every joint.

## One opening, two materials

```haskell
import Ametsuchi.Masonry qualified as M

opening :: M.Opening Float
opening = M.Opening 1 2 0.8

parts :: ([M.Triangle Float], [M.Triangle Float])
parts = M.portal n opening 4 3.6 0.4 0.15 0.055
  where n = M.segments (1.15 :: Float) 0.003
```

The opening is 2 m wide. Its vertical sides end at 2 m and the elliptical
head rises 0.8 m above them. Use zero rise for a rectangle, or zero jamb
height for a half ellipse. The origin is at the centre of the foot. X runs
right, Y up, Z towards the viewer. Each triangle contains three XYZ tuples
wound counterclockwise from outside. Coordinates are local metres.

The example returns a 4 m wide, 3.6 m high, 0.4 m thick wall and a second
batch of trim 0.15 m wide projecting 0.055 m on both faces. Draw both
batches together. Only the joined shell is closed. Set the projection to
zero for a flush border. The trim adds its width to both semi-axes of an
ellipse. It is a concentric ellipse, not a constant normal offset.

| Function after the segment count and opening | Result |
| --- | --- |
| `wall width height depth` | Solid wall around an unobstructed passage |
| `frame trim depth` | Free-standing U with two feet at ground level |
| `window trim depth` | Closed rim with the sill below the origin |
| `pane` | Front-facing sheet at Z = 0, ready for a glass material |
| `outline` | XY samples from the left foot up and around to the right foot |

Use the same segment count for the pane and its rim. `segments` takes
the largest outer semi-axis and the desired chord error in metres. For
example, a 1.15 m radius and 3 mm budget select 32 segments. Counts round
up in powers of two between 4 and 256. This preserves the previous samples
when refining the curve. The cap can override very small error budgets.
Choose detail once per asset or use hysteresis around distance thresholds.

`M.curb 0.2 0.15 [(0,0),(2,0),(2,3)]` turns an open XZ polyline into a
20 cm wide kerb rising 15 cm from Y = 0. Corners share a mitred joint.
Keep distant spans clear of one another. The builder rejects local folds
and extreme mitres but does not check global path intersections.

Use positive, finite dimensions with room for the opening and trim on
both sides and above. Rejected input produces empty lists. Use local
coordinates and choose dimensions distinguishable at the selected precision.

## One seed, three trees

```haskell
import Ametsuchi.Botany qualified as B

cape :: B.Tree Float
cape = B.grow B.Near 42 B.broadleaf (B.Site 4.7 0.8 (0.72,0) (0,0))
```

The site gives nominal height, maturity and two XZ vectors. Lean affects
the trunk. Light bends the tips more strongly. Compare the cape with
`B.Site 4.7 0.1 (0,0) (0.95,0)`. Change seed for a different individual.
For bare branches set `B.leafScale` to zero on the habit.

Build once per site, habit, seed and detail. Shared limbs retain their IDs
and geometry at Far, Mid and Near. Each pair of children shares the section
area at the parent's tip. Clusters move to the remaining tips when simplified.
Use their half axes and yaw in radians to place foliage. Wind animation,
materials and rendering belong to the caller. `B.scatter` gives a progressive
planting sequence in an ellipse. Sample the ground before accepting each
plant, as in [Grove.hs](../examples/Grove.hs).

## Reproduce the example

From the source root with GHC and the bundled packages available, run

```sh
runghc -XGHC2021 -isrc examples/Grove.hs
runghc -XGHC2021 -isrc examples/Arcade.hs > site/arcade-data.js
```

Open `site/arcade.html`. [Arcade.hs](../examples/Arcade.hs) exports the
front triangles and projected branches in millimetres. The count covers
all faces of one gateway. The scenery behind it is an illustration.

These are Haskell library functions. Version 1 world JSON, CLI commands,
MCP tools and the optional HGIO viewer retain their existing scope. To use
these meshes in a game, pass the returned geometry to its renderer.
