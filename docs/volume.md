# Can the traveller pass through the arch?

A 60 cm wide traveller can walk through the middle of a doorway. Move
the path 60 cm to one side and the upper corner of the body hits the arch.
Run the [complete example](../examples/Doorway.hs) from the source root.

```sh
runghc -XGHC2021 -isrc examples/Doorway.hs
```

The walker descending from 8 m to 0 m reaches a 4 m roof at `Hit "house"
0.5 (0,1,0)`. The centred walk gives `Clear`. On the offset path, the
front of the box reaches the stone at `Hit "gate" 0.375 (0,0,-1)`.
The example also tests a diagonal tower wall and filters escape candidates
to keep just the one with a supporting roof.

## Build once, draw and query the same solid

```haskell
import Ametsuchi.Masonry qualified as M
import Ametsuchi.Volume qualified as V

crossing :: Float -> Maybe (V.Sweep String Float)
crossing x = do
  walker <- V.body 0.3 1.7 0.3
  gate <- V.wall 32 (M.Opening 1 1.4 0.6) 4 3 0.4
  pure (V.sweep walker (x,0,-2) (x,0,2) [("gate",gate)])
```

`body` takes horizontal half width, full height and horizontal half depth.
All positions refer to the centre of the feet. Use metres and Y up.
Choose Float or Double for the scene. Keep features large enough to be
distinguishable at the chosen coordinate precision.

| Builder | Occupied region |
| --- | --- |
| `block low high` | The entire box from the minimum corner to the maximum corner, including the roof. |
| `prism ring bottom top` | A strictly convex XZ footprint extruded between two Y levels. Either winding works. A repeated closing vertex is optional. Skip duplicate and collinear points. |
| `wall n opening width height depth` | The solid of [Masonry.wall](arcade.md), with a passage along Z. The opening reaches the foot of the wall. |

Invalid dimensions or rings give `Nothing`. Check the result while
building the scene. Use `quarterTurn` around the origin to point the
passage along X, then `translate`. Feed `triangles` to your renderer.
Make a sealed house from a solid block or prism. For an accessible
interior build separate walls with real openings and a roof slab.
A visible frame on a solid block alone leaves the block sealed.

## Move, resize and resume

`sweep body fromFoot toFoot scene` checks a straight translation at fixed
body dimensions. The scene is a list of pairs of a caller key and a volume.
The query clips a line against expanded faces. A prism also needs the box
axes at its corners. For an arch, every head corner must clear every chord
while the body overlaps the wall in depth. There is no sampling interval.

| Result | Meaning |
| --- | --- |
| `Clear` | No entry. Sliding along a surface, moving away and a single grazing touch are clear. |
| `Hit key t normal` | First approaching contact. The fraction runs from 0 to 1 inclusive. The unit normal points out of the obstacle. |
| `Inside key` | The starting body penetrates a solid. Resolve it before moving. |
| `Invalid` | An invalid translation, non-finite query or unrepresentable expanded bound prevents a valid sweep. |

An initial overlap takes precedence. At equal times the earlier scene
entry wins. For ties within one solid, Y precedes X and Z, followed by
profile edges in order. Recheck the final foot after rounding a hit
position. For a slide, remove the inward velocity component and sweep
the remaining displacement again.

Use `free newBody foot scene` at a resize, when recording a checkpoint
and when restoring it. Resting contact is allowed. If already embedded,
`exits` returns up to six axial escape poses in increasing distance.
It rejects paths through a new obstruction and tests each destination
against the whole supplied scene. Supply nearby obstacles too. When
no candidate is suitable, try a previously verified pose. Always
recheck terrain, support and game rules. A free pose can be in mid-air
or beneath a floor. These queries do not plan a route out of a room.

The new functions belong to the Haskell library. The existing world
format, CLI and MCP tools are unchanged.
