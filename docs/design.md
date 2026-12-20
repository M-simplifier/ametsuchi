# Build a level from plots along a path

A plot is a list of ordinary Ametsuchi nodes. `placeAlong` copies it at named stations on a polyline or spline. Use separate plots to lay stepping stones, add railings near an entrance, and place trees beside the same path.

## Walk across the lagoon

[Walk.hs](../examples/Walk.hs) builds a lagoon with a curved chain of solid stepping stones, paired markers, rails at both shores, trees on small islands, and a lookout gate. The path provides the positions and headings for all of those layers. The source world includes `spawn` and `goal` triggers for a game adapter.

```sh
cabal exec runghc -- -isrc -XGHC2021 examples/Walk.hs > walk.json
```

The program writes the source world as JSON. Load it through the same world import as a hand-authored scene. The shapes and uses come from the standard scene format.

## Add a row or mark one place by name

```haskell
import Ametsuchi.Design
import Ametsuchi.Route
import Ametsuchi.Types

trail :: Either [String] World
trail = do
  path <- either (Left . pure . show) Right
    (spline OpenPath 32 [V3 0 0 0, V3 0 0 10, V3 6 0 20])
  marks <- either (Left . pure . show) Right (regularStations (Spacing 1 2 8))
  stones <- either (Left . pure . show) Right (placeAlong "trail" path marks [stone])
  signal <- either (Left . pure . show) Right
    (placeAlong "signs" path [Station "bend" 10] [lantern])
  assembleWorld 37 [stones, signal] []
  where
    stone = Node "slab" Nothing (Pose (V3 0 (-0.2) 0) 0)
      (Primitive (Cylinder 1.12 0.6)) "#b4b7a0" Solid ["walkable"]
    lantern = Node "lantern" Nothing (Pose (V3 1.6 0.4 0) 0)
      (Primitive (Ball 0.18)) "#ffe4a4" Scenic ["lamp"]
```

For root nodes, local X gives the offset to the right, local Y follows the path frame's up axis, and local Z moves along the tangent at the station. The node stays upright in the world and its yaw is relative to the path heading. To put a roof on a column or a crown on a trunk, use an ordinary parent reference within the plot. Each copy resolves its own child nodes and generated part attachments.

Stations outside the path are errors. An open path includes both ends. A closed path takes stations from zero up to the lap length, with the lap boundary represented by station zero. Use `regularStations` for rows at an exact pitch and named stations for authored features such as an entrance or a landmark.

`placedId "trail" "3" "slab"` yields `trail:3:slab`. A retouch can target that ID after you extend the row or move the path. Inserting or reordering explicitly named stations also preserves their IDs. `assembleWorld` joins the layers and checks the entire world with the normal compiler, including ID conflicts, dimensions and retouches.
