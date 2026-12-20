# Export a scene and inspect its plan

`Ametsuchi.Export` accepts the visible `Part` values from a compiled world. Write the returned text as UTF-8. Keep the source world JSON for editing and use each part's ID to connect an exported object back to that world.

```sh
ametsuchi gltf world.json scene.gltf
ametsuchi plan world.json plan.svg
ametsuchi obj world.json scene.obj
```

The CLI uses 24 sides for curved meshes. Set a different detail level through the Haskell API.

```haskell
import qualified Ametsuchi.Export as Export
import Ametsuchi.Types (Part)
import System.IO (IOMode (WriteMode), hPutStr, hSetEncoding, utf8, withFile)

writePreviews :: [Part] -> IO ()
writePreviews parts = do
  save "scene.gltf" (Export.gltf 24 parts)
  save "plan.svg" (Export.plan parts)
  where
    save path text = withFile path WriteMode $ \file -> do
      hSetEncoding file utf8
      hPutStr file text
```

## Import the 3D scene

`gltf detail parts` produces a single `.gltf` file with an embedded binary buffer. It uses right-handed coordinates in metres with Y up. The node transform places its base centre, turns local +Z towards +X for positive yaw, and scales the shared mesh to the part's dimensions. Identically shaped primitives use the same geometry buffer regardless of size or paint.

Meshes have outward-wound faces with smooth normals on balls and cylinder sides. Cylinder caps and polyhedral edges have sharp normals. Each paint colour maps from sRGB to a linear base colour in a matte glTF material. `detail` is the number of sides in curved rings and is clamped from 3 through 64. Balls and cylinders are tessellated inside their analytic surfaces. [glTF 2.0 specification](https://registry.khronos.org/glTF/specs/2.0/glTF-2.0.html#meshes)

Each glTF node uses the part ID as its `name`. In `extras`, `ametsuchi` holds the compiled part object with its owner ID, pose, shape, paint, use and tags. `bounds` holds its analytic world-space bounds in metres. The `POSITION` accessor's bounds refer to the shared mesh before applying the node transform. Use the world data to interpret `solid`, `scenic` and `trigger` in a game engine.

`obj detail parts` produces a Wavefront OBJ with world-space vertices and normals. Each object has a source comment with the compiled part as JSON. Use glTF to carry materials and transforms into an importer.

## Read the top view

`plan parts` produces a standalone SVG. +X points right and +Z points down. The grid and scale bar use metres. Balls and cylinders appear as exact circles. Block, ramp and roof outlines are projections of their rotated bases. The arrow points uphill on a ramp and the line on a roof marks the ridge. Dashed outlines identify trigger volumes.

Parts are painted in order of their maximum height, so a taller object can cover the footprint of a lower one. The drawing prints IDs where room allows. The SVG group for each part includes `data-part-id`, `data-owner`, `data-use`, `data-tags` and a `<title>` with its ID and tags. Read `data-tags` as a JSON array of strings.
