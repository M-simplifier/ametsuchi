# Move a support without leaving its prints behind

[Try the courtyard](https://m-simplifier.github.io/ametsuchi/yard.html?lang=en) · [Run the Haskell example](../examples/MovingDeck.hs) · [Walkable surfaces](terrain.md)

Two animals take nine steps. Two pairs of steps land in the same patches
of grass. Four marks remain on the ground and three on a crate. Move the
crate four metres to the right and turn it through a quarter turn. Where
should each mark appear?

## Compare two poses

With the Windows ZIP, open `yard.html` offline or run these commands in
the extracted directory. For a source checkout, use
`cabal run ametsuchi --offline --` in place of `.\ametsuchi.exe`.

```powershell
.\ametsuchi.exe trail examples/yard.json examples/footsteps.json
.\ametsuchi.exe trail examples/yard.json examples/footsteps.json examples/yard-moved.json
.\ametsuchi.exe sight examples/yard.json 2 0.4 2 2 0.4 -2
.\ametsuchi.exe sight examples/yard-moved.json 2 0.4 2 2 0.4 -2
```

The same lid point `[0.5,0.25]` moves from `[-1.5,0.8,0.25]` to
`[2.25,0.8,-0.5]`. The sightline was clear. It now meets the box
one metre along a four-metre segment. Open [the steps](../examples/footsteps.json)
and change `at` from 4 to 18 to let the two lightly used patches recover.
At 40 all seven patches have recovered.

The request has five fields. Distances are in metres, time in seconds.

| Field | Meaning |
| --- | --- |
| `cell` | Positive grid spacing. Each support has a grid centred on its local origin. |
| `recovery` | Nonnegative wear lost per second. Use 0 for permanent impressions. |
| `at` | Observation time, at or after the last deposit. |
| `tolerance` | Nonnegative vertical tolerance for landing on the original top. |
| `steps` | Ordered rows of `[time, actor, part, [x,y,z], pressure]`. Actor and part are strings. Pressure is a positive increment. |

`trail WORLD STEPS [OTHER]` takes all the contacts in the first world,
using the solid block part IDs from `inspect`. Use a new key if a different
object replaces a block. The result includes both revisions, time, step
count, and live patches in key and grid order. Each patch reports the
last actual point in its cell, local coordinates and current wear.
A missed initial contact fails with its step index. A missing or changed
destination yields a null position and a reason, keeping the local mark.
The tool trusts the supplied landing events. It does not infer hidden
contacts, collisions or a route between the two poses.

## Work at the instant of contact in Haskell

```sh
runghc -XGHC2021 -isrc examples/MovingDeck.hs
```

The [raft example](../examples/MovingDeck.hs) uses a moving surface and a
separate chart for the bank. Both modules accept `Float` and `Double`.
Give each support a stable key. Keep one application clock and commit each
accepted step once. Retain a step log in the application if you need the
identity of each walker. Two accepted steps by the same walker still count twice.

1. Build a horizontal top with `Surface.flat`. The X and Z dimensions are
   **half extents**. Positive yaw turns +Z towards +X. Capture the actual
   foot with `Trail.contact tolerance top worldPoint`. A point must lie
   inside the footprint. For a terrain chart use `Trail.localContact key (u,w)`
   and sample the terrain height separately.
2. For a planted foot, `Trail.carry dt oldTop newTop contact` returns a
   position and an average rigid-motion velocity over the interval. `dt`
   must be positive. Keep the original local contact through the ride.
   After liftoff use `Trail.reproject newTop contact` for the print.
   Changed keys and points outside a resized face fail. Coordinates are
   material distances, so changing the size does not stretch a print.
3. Give `Trail.newTrail` a spacing and recovery rate. Pass
   `Trail.Step actor time contact pressure` to `Trail.record`, or send a
   chronological batch to `recordMany`. At each deposit, subtract elapsed
   recovery down to zero, add pressure, then cap at one. A cell centred at
   zero spans [-size/2, size/2) on each axis. For a softer visual edge,
   use the strength to shade grass or mix two materials.
4. `wearAt` reads one cell. `patches` lists live cells. Both are read-only.
   Reads can jump ahead without changing later results. To rewind past
   the latest write or prune, use an earlier immutable snapshot. Use
   `prune` occasionally to remove fully recovered cells. It preserves the
   deposition times of surviving marks. With n stored cells, individual
   reads and writes cost O(log n), a full listing or prune costs O(n).
   Storage grows with distinct cells until pruned. `cellCount` includes
   expired cells pending pruning.
5. Wind can accelerate recovery. Pass accumulated exposure in place of
   seconds to **both** deposits and observations. A gust doubling the rate
   for six seconds adds six extra exposure units. Independent climates or
   materials can use separate trails. Apply weather over the elapsed
   interval so a new gust only affects recovery from its onset.

For a saved snapshot, store grid settings, clock, and the live local points
with their strengths. Restore each as a deposit at that same clock value
on an empty grid, then prune at that time to set the lower time bound.
Preserve the original event stream if you need exact floating-point replay.

## Test a proposed pose before committing it

`Placement.box height top` expects a rectangular top. `moveBox` takes an
absolute **top** centre and yaw. A compiled block's pose instead locates
its **base**. Use `fromPart` and `boxPart` to cross this boundary.

* `supportedBy tolerance pad box` checks all four bottom corners against
  one horizontal rectangular or elliptical support. Tolerance covers
  vertical error and expands the pad's two half extents. Use a small
  tolerance for rounded coordinates. A support must have a different key.
  For uneven terrain, inspect `baseCorners` and test the interior separately.
* `overlaps` tests positive volume between two upright boxes at a single
  pose. Face contact is allowed. This is a floating-point test without a
  clearance margin. Check the travelled path separately for fast motion.
* `standAt rim x z box` reserves a rim on the lid. Use `boxGround` with
  `Ground.highest` for the walkable height or `boxSurface` with
  `Surface.nearestBelow` to keep support identity. Check headroom separately.
* `boxHit` returns the first segment fraction, including endpoints.
  Use `boxPart` with a scene key and a colour such as `#bf7544` to share
  that volume with mesh generation or scene-wide visibility checks.

Keep one accepted pose per key. Replace the old pose for all queries at the
same simulation instant. The library supplies pure tests. The host decides
ownership, successful actions and what to do when a move is rejected.
