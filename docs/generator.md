# Generated houses, trees, bridges and terrain

Choose a form for a node and give the node a name. The world compiler resolves its position and expands the form into parts. A house called `teahouse` has a wall part named `teahouse/walls` and a pane named `teahouse/front/0/left/glass`.

To colour just that pane, add this `Touch` to the world's `touches` list.

```haskell
Touch "teahouse/front/0/left/glass" (V3 0 0 0) (Just "#eac18a") False
```

Each part keeps the node's name as its owner and carries the node's tags alongside labels such as `house`, `front`, and `window`. Walls, roofs, trunks, decks and terrain tiles inherit the node's `Use`. Glazing, trim, foliage, planks and bridge supports are `Scenic`.

## Sizes, placement and part names

All positions below are relative to the node. Distances are in metres, Y points up, and indices start at zero. Replace `id` in a part name with the name you gave the node.

| Form | Placement and detail | Part names you can retouch |
| --- | --- | --- |
| `House (V3 width height depth) storeys` | The wall block has the given dimensions and its base is centred at the origin. The façade faces +Z. The gable extends over the walls. The door is façade detail on a solid wall. | `id/walls`, `id/roof`, `id/chimney/cap`, `id/door`, `id/front/0/left/glass` |
| `Street count pitch` | The first plot starts at X = 0. Each additional plot starts another pitch along +X. Houses face +Z and vary in setback, height, roof and finish. | `id/house/0/roof`, `id/house/1/front/0/right/sill` |
| `Grove width depth count` | Trunks take root at Y = 0 within the centred footprint. The canopy mix includes linden, alder and cedar silhouettes. | `id/tree/0/trunk`, `id/tree/0/crown`, `id/tree/0/crown/lobe/1` |
| `Terrain (V3 width relief depth) subdivisions` | Tiles fill the centred footprint. Their bases sit at Y = 0 and their tops vary within the relief. | `id/tile/0/0`, with the X index first and the Z index second |
| `Bridge from to width` | The centre of the deck's top reaches each endpoint. Inclined decks use a solid ramp wedge. | `id/deck`, `id/plank/0`, `id/trestle/0/beam`, `id/trestle/0/leg/left` |

House windows use `id/{front,back,left,right}/storey/{left,right}/detail`. Storey `0` is at ground level. Left and right within a façade are relative to facing out from the house. Window details include `glass`, `frame`, `sill`, `mullion`, `transom` and `shutter/left` or `shutter/right`.

The endpoints of a bridge need a nonzero horizontal separation. Boards and trestles are numbered from the lower end on an incline and from `from` on a level crossing. Trestle footing heights are relative to the lower endpoint.

## What stays attached during edits

Part names follow the node ID and the part's role. Moving or recolouring a node preserves its parts' names. Adding a house at the end of a street or more trees to a grove preserves the earlier parts and their positions. The world seed and the node ID select variation locally, so adding a node elsewhere leaves existing assemblies alone.

Changing a form, the subdivision grid or the length of a bridge can change the geometry at an address and can add or remove addresses. When changing a grid or crossing, check any retouches on its tiles, planks and trestles.

The generators support 1–12 storeys per house, 1–128 houses per street, 1–1024 trees per grove, and 1–64 terrain subdivisions along each axis. A bridge has one deck, up to 96 boards and up to 24 trestles. Dimensions must be positive. A primitive expands to a single part with the node's ID, and a group supplies a frame for its children.
