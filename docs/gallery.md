# The Tidal Glass

The last visitor has left a cutaway museum gallery. Four columns frame an aisle of brass inlay. Three illuminated studies show the tide at different heights, and their blue glass float sits in the open display frame. A guard watches from the amber marker to the southeast. The turquoise floor marker shows a point on the west approach to the display.

The [hand-authored world](../examples/gallery.json) puts a solid linen screen across the west lane. The [proposed edit](../examples/gallery-edit.json) moves the screen into the guard's view of the approach and lifts the low cordon at the lane's entrance. The guard can still see the float. The `tidal-glass` part is a trigger that a game can use as the object to take.

## Compare the gallery in Studio

From the directory containing the Windows executable, save the proposal, apply it to a new world file, and export both versions into the same review. On other platforms use `ametsuchi` on your path and redirect the proposal as UTF-8.

```powershell
.\ametsuchi.exe propose examples/gallery.json examples/gallery-edit.json | Set-Content -Encoding UTF8 gallery-proposal.json
.\ametsuchi.exe apply examples/gallery.json gallery-proposal.json gallery-edited.json
.\ametsuchi.exe review examples/gallery.json gallery-review.html gallery-edited.json
Start-Process .\gallery-review.html
```

The initial 3D view faces the open south and east sides. Look from the entry to the three tide studies, then find `tidal-glass` in the parts list and select **Focus part** to inspect its frame. Use **Fit view** to return to the whole gallery. Switch to **Plan** and toggle **A** and **B** to see the screen move from the dark west lane to the central aisle. Turn on **Collision** to pick out the screen, the solid columns, and the gap between the two cordon posts.

## Check what the guard can see

Use the same observer and target coordinates before and after editing. All coordinates are world-space metres, with Y up.

```powershell
.\ametsuchi.exe sight examples/gallery.json 6.8 1.65 3.6 -3.2 1.35 -2.8
.\ametsuchi.exe sight gallery-edited.json 6.8 1.65 3.6 -3.2 1.35 -2.8
.\ametsuchi.exe sight gallery-edited.json -3.2 1.35 -2.8 0.2 1.58 -4.7
.\ametsuchi.exe sight gallery-edited.json 6.8 1.65 3.6 0.2 1.58 -4.7
```

| Segment | Original | Edited |
| --- | --- | --- |
| Guard eye to west approach | Clear | `linen-screen-panel` blocks at fraction `0.4828125` |
| West approach to the float | Clear | Clear |
| Guard eye to the float | Clear | Clear |

The cover changes who can see the approach while keeping the display in view. Use a lower segment to see the cordon rail that a head-height ray passes over.

```powershell
.\ametsuchi.exe sight examples/gallery.json -6 0.55 6 -6 0.55 3.2
.\ametsuchi.exe sight gallery-edited.json -6 0.55 6 -6 0.55 3.2
.\ametsuchi.exe sight examples/gallery.json -6 1.35 3.1 -6 1.35 -2.9
.\ametsuchi.exe sight gallery-edited.json -6 1.35 3.1 -6 1.35 -2.9
```

At Y `0.55`, the rail blocks the entrance segment in A and B is clear. Farther into the lane at Y `1.35`, the screen blocks the aisle in A and the same segment is clear in B. Each result measures a centreline. Use your actor's clearance test when turning these points into a movement route.

## Probe the cover and the approach

```powershell
.\ametsuchi.exe probe examples/gallery.json 1.8 1.35 0.4
.\ametsuchi.exe probe gallery-edited.json 1.8 1.35 0.4
.\ametsuchi.exe probe gallery-edited.json -3.2 1.35 -2.8
```

At the screen's new position, `covering` changes from an empty list to `["linen-screen-panel"]`. At the approach point the list stays empty and `gallery-floor` provides support at Y `0`. The sight result confirms that the screen hides this point from the guard.
