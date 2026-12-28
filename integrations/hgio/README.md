# Ametsuchi on Haskell Game IO

Open a saved Ametsuchi world in the Windows orbit viewer or render it directly
to PNG. Both commands load the version 1 world JSON, run the Ametsuchi compiler
and draw its tessellated parts with Vulkan.

## Build and open the canal court

Place the two source checkouts next to each other. Use Haskell Game IO
`v0.4.1.0` and the Windows x64 GHC and Cabal toolchain. The integration was
built with GHC 9.14.1 and Cabal 3.18.2.0.
An ASCII checkout path avoids a Windows `llvm-ar` path encoding error.

```powershell
git clone https://github.com/M-simplifier/ametsuchi.git
git clone --branch v0.4.1.0 https://github.com/M-simplifier/haskell-game-io.git
Set-Location ametsuchi/integrations/hgio
cabal build --offline exe:ametsuchi-hgio
cabal run --offline exe:ametsuchi-hgio -- view examples/canal-court.json
```

Drag or use the arrow keys to orbit. Scroll or use **+** and **-** to zoom.
**Home** restores the opening angle and **Esc** closes the viewer. The opening
camera fits the visible parts.

The GPU driver needs Vulkan 1.3, dynamic rendering and D32 depth. The viewer
also needs the Win32 surface and swapchain maintenance extensions supported by
Haskell Game IO. [Haskell Game IO renderer requirements](https://github.com/M-simplifier/haskell-game-io/blob/v0.4.1.0/docs/renderer.md)

## Render a still

```powershell
New-Item -ItemType Directory -Force captures
cabal run --offline exe:ametsuchi-hgio -- still examples/canal-court.json captures/court.png --size 1600x900 --eye 8 10 32 --target 0 3 -6
cabal run --offline exe:ametsuchi-hgio -- still ../../examples/harbour.json captures/harbour.png --look dusk --sea --eye 12 9.5 33.5 --target 3.2 6.6 -4 --fov 55
```

Omit the eye and target to fit the scene automatically. Explicit coordinates
use the world axes and metres. Set the vertical lens angle with `--fov`, from
16 to 100 degrees. Both commands accept `--look daylight` or `--look dusk`.
`still` requires a new output filename in an existing directory and uses the
windowless renderer. Both image dimensions can range from 64 to 4096 pixels.

## Compare the shade under an awning

Both commands accept `--contact`. The default, `broad`, keeps the appearance of
viewer 0.1.0.0. Choose `tight` to reduce dark fringes around narrow posts in
front of a distant surface. This can also soften the shading at a real seam.
Choose `off` to isolate the effect. Shadows cast by sunlight stay visible in
all three modes.

Run the following after creating the captures folder above. Compare the steps
behind the left post of the striped awning, then the base of the post itself.

```powershell
foreach ($mode in 'broad', 'tight', 'off') {
  cabal run --offline exe:ametsuchi-hgio -- still ../../examples/harbour.json "captures/awning-$mode.png" --size 720x405 --eye 4 3.5 10 --target 1.5 3 -0.5 --fov 42 --contact $mode
}
```

For a repeatable check in PowerShell 7, render the bundled canal court to a
fresh folder. This compares the default with the explicit modes on your GPU
and checks that the viewer rejects an unknown mode.

```powershell
./CheckContact.ps1 -Exe (cabal list-bin --offline exe:ametsuchi-hgio) -Destination captures/check
```

Only the optional viewer needs Haskell Game IO 0.4.1.0. It reads saved
worlds with Ametsuchi 0.1 through 0.3. The new Haskell-only tree and
masonry meshes are separate from the saved world format.

## Parts and materials

Solid and scenic parts are visible. The viewer uses the compiled pose, paint
and retouches, so generated and edited geometry follow the same path.
`Trigger` volumes are left out of the draw list. Source tags let a scene
author select two additional finishes.

- `emissive` increases the brightness of a lamp or piece of glass using its
  paint colour.
- `water` adds ripples and sky reflection to the upper surface. The largest
  tagged block supplies the plane for reflections of nearby geometry. Water
  at other levels uses the sky.

For an open-water scene, add `--sea` to either command. The backdrop draws
the largest water plane out to the horizon.

The geometry packing and camera are in [Scene.hs](src/Ametsuchi/HGIO/Scene.hs).
[Renderer.hs](src/Ametsuchi/HGIO/Renderer.hs) shows how a Haskell Game IO
application can share a resident mesh, depth shadows, contact shading and
display colour between interactive frames and windowless captures.

Ametsuchi and this integration use the repository's [MIT license](../../LICENSE).
For binary redistribution, consult the upstream notes and the notices for
the dependency closure and toolchain you link. [Haskell Game IO Windows redistribution notes](https://github.com/M-simplifier/haskell-game-io/blob/v0.4.1.0/docs/windows-package.md)
