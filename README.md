# Ametsuchi · あめつち

[日本語](README.ja.md) · [Try it in the browser](https://m-simplifier.github.io/ametsuchi/en/) · [Open Bellwater](https://m-simplifier.github.io/ametsuchi/harbour.html) · [Download for Windows x64](https://github.com/M-simplifier/ametsuchi/releases/latest/download/Ametsuchi-Windows-x64.zip)

Can you move a street across town and still catch the same one-second glimpse of a lighthouse from a moving train? What else would that move change?

Ametsuchi is a world authoring library and toolkit from Masaya’s Studio. Write a place as pure Haskell functions or editable JSON. Trace what a player could see, look for places that deliver an intended moment, and keep individual hand edits when the surrounding town grows.

![Bellwater at sunset, rendered with the HGIO adapter](https://m-simplifier.github.io/ametsuchi/harbour-vulkan-dusk.png)

## Ride a ferry across two maps in 0.3.2

The station number changes from 1023.5 to −5.5 in half a second. How fast is the ferry moving? `Ametsuchi.Atlas.Seam` puts both positions on one chart. `Ametsuchi.Surface.Ride` measures how fast the water rises under a moving foot. [Run the Haskell example](examples/Ferry.hs) · [Coordinates, waves and contact](docs/ferry.md)

## Sweep a body through a doorway in 0.3.1

Can a traveller clear an arch at speed? `Ametsuchi.Volume` draws its triangles and checks motion from the same shape. Build a sealed house, a convex tower or a wall with a passage. Get the first contact, an outward normal or escape candidates for an embedded body. [Run the Haskell example](examples/Doorway.hs) · [Movement and recovery](docs/volume.md)

## Build arches and grow trees in 0.3

[Open the sea breeze arcade](https://m-simplifier.github.io/ametsuchi/arcade.html?lang=en) and switch from 4 to 64 arc segments. Watch the joints between the wall and rim. Move a tree from a sheltered garden to a windswept cape. The Windows ZIP includes the offline example in `arcade.html`.

[Masonry](examples/Arcade.hs) produces triangles for passages, window frames, glass and curbs. [Botany](examples/Grove.hs) produces tapered branches, foliage clusters and planting positions. Both are additive Haskell APIs. Existing JSON and CLI workflows stay the same. [Dimensions and examples](docs/arcade.md)

## Follow footprints in 0.2

[Move the crate in the yard](https://m-simplifier.github.io/ametsuchi/yard.html?lang=en). Prints on the lid turn with it while tracks in the grass fade in place. The Windows ZIP includes the offline example in `yard.html`.

```powershell
.\ametsuchi.exe trail examples/yard.json examples/footsteps.json examples/yard-moved.json
```

`Ametsuchi.Trail` records a point in its support's own frame. `Ametsuchi.Placement` uses one box pose to test footing, support and sightlines. The 0.1 API and saved worlds still work. [Moving raft example](examples/MovingDeck.hs) · [Tracks and recovery](docs/trails.md)

## Take your first look

Unzip the [Windows build](https://github.com/M-simplifier/ametsuchi/releases/latest). Open **harbour.html** locally. Pick a window above the quay, change the glass colour, and download the edits. Move the downloaded file into the unzipped folder as `edits.json`. In PowerShell, run these commands there.

```powershell
.\ametsuchi.exe inspect examples/harbour.json inn/front/0/left/glass
.\ametsuchi.exe apply examples/harbour.json edits.json my-town.json
.\ametsuchi.exe review examples/harbour.json compare.html my-town.json
```

Open `compare.html` to switch between the two towns from the same viewpoint. Save notes with the camera, selection and revision. An artist or an agent can return to that exact view. [Review guide](docs/review.md) · [CLI](docs/cli.md) · [Stdio MCP](docs/mcp.md)

## Move the street

```sh
ametsuchi solve
ametsuchi baseline old.json
ametsuchi witness 0 moved.json
ametsuchi review old.json street.html moved.json
ametsuchi trace old.json examples/trace.json
ametsuchi search old.json examples/search.json
```

The first command enumerates 104 streets. Three preserve the sightline in the exact planar model. One of those also passes the cart. The last two commands use explicit camera samples and compiled 3D geometry. Their results depend on sampling and the dimensions of the actual solids. [Reproduce and modify this experiment](docs/experience.md).

## Build from source

Use GHC 9.6 or newer within the Cabal bounds. From a source checkout, run the commands below. The library and CLI use packages shipped with GHC. The optional [HGIO renderer](integrations/hgio/) has its own project.

```sh
cabal build all --offline
cabal test all --offline
cabal run ametsuchi --offline -- review examples/harbour.json harbour.html
```

Use `cabal run ametsuchi --offline --` in place of `ametsuchi` in CLI examples. See [the Windows distribution guide](docs/windows.md) for the release build. If your Windows toolchain has trouble with non-ASCII paths, use a short ASCII checkout and build directory.

## Choose a way in

| I want to… | Start here |
| --- | --- |
| Place a district, grow a house, keep one window | [Worlds and edits](docs/world.md) · [Generators](docs/generator.md) · [JSON](docs/format.md) |
| Change a guard's view in a night gallery | [The Tidal Glass](docs/gallery.md) · [Geometry](docs/geometry.md) · [Spatial queries](docs/spatial.md) |
| Shape a journey and design the ground underfoot | [Design](docs/design.md) · [Routes](docs/route.md) · [Terrain, motion and districts](docs/terrain.md) |
| Sculpt a sea arch or give trees the same gust of wind | [Landforms](docs/landform.md) · [Fields](docs/field.md) |
| Define an observation or search for a witness | [Haskell observation API](docs/observe.md) · [CLI experiments](docs/experience.md) |
| Carry the result into another tool | [glTF, OBJ and SVG](docs/export.md) · [Examples](examples/) |

## Scope and limits

Version 0.1 is an authoring tool. Your game supplies its movement model, actors and runtime. The JSON format covers the named scene, procedural forms, relationships and retouches. Continuous fields, arbitrary Haskell functions and game-specific rules live in the Haskell API. A browser review edits individual generated parts. General construction, parenting and structural changes use Haskell or the CLI. A successful observation certifies the specified model or samples. Play the result to judge the experience.

The public API and format can change during 0.x. Keep the source world with the version that made it.

## License and feedback

Original code and examples are [MIT licensed](LICENSE). The Windows binary includes separately licensed compiler runtime components and a replaceable GNU MP library. [Notices and sources](docs/windows.md). We welcome [issues](https://github.com/M-simplifier/ametsuchi/issues) only. External pull requests and code submissions are closed. [Contribution policy](CONTRIBUTING.md).
