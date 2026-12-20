# Sea cliffs, overhangs and caves

`Ametsuchi.Landform` models terrain as a volume. The built-in sea cliff has an arch open to daylight at both ends. Walk on the crest, see the underside of the roof from the water, or sample the submerged rock beneath the opening.

```haskell
import qualified Ametsuchi.Landform as Land

cliffMesh :: Either Land.LandformError Land.TerrainMesh
cliffMesh = Land.extractClosedMesh Land.seaCliffGrid Land.seaCliff
```

Coordinates are in metres with Y up. To frame the arch, try an eye at `(19, 13, 56)`, a target at `(-1, 3, 0)` and a water plane at `y = -0.8`.

## Carve a new passage

`sampleField field point` returns a negative value in rock, a positive value in air and zero at a surface. `heightField` fills the space below a function of X and Z. Limit that volume with a box, then subtract a tunnel along a polyline.

```haskell
import Ametsuchi.Types (Bounds (..), V3 (..))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Ametsuchi.Landform as Land

carvedRidge :: Land.Field
carvedRidge = Land.smoothDifference 0.65 ridge passage
  where
    footprint = Land.box (Bounds (V3 (-9) (-4) (-5)) (V3 9 8 5))
    crest = Land.heightField (\x z -> 5 + 0.6 * sin (0.3 * x + 0.2 * z))
    ridge = Land.smoothIntersection 0.6 footprint crest
    passage = Land.tunnel 2.2 (V3 (-1) 1 (-6) :| [V3 0 1 0, V3 2 1 6])

ridgeMesh :: Either Land.LandformError Land.TerrainMesh
ridgeMesh = Land.extractClosedMesh grid carvedRidge
  where
    bounds = Bounds (V3 (-11) (-6) (-7)) (V3 11 9 7)
    grid = Land.Grid bounds (Land.GridSize 52 32 32)
```

`difference rock passage` gives a sharp rim. A positive blend width in `smoothDifference` softens that rim where the field values approach each other. Use `placeField` with a `Pose` to move and yaw a reusable field, such as a recess cut with a capsule. Custom continuous fields are accepted through `implicitField`. The `heightField` magnitude is vertical clearance. Use field signs for solid queries and establish a distance bound before using magnitudes to choose a ray or collision step.

## Query a floor or ceiling

`columnSurfaces` scans from bottom to top at a fixed X and Z and refines each bracketed crossing. Use the crossing direction to identify which surfaces support the player from below.

```haskell
archColumn :: Either Land.ColumnError [Land.SurfaceHit]
archColumn = Land.columnSurfaces (Land.Column 9 0 (-6) 14 80) Land.seaCliff
```

At the centre of the arch, the column enters the seabed around `y = -4.45`, leaves it at the submerged passage floor near `-2.73`, enters the roof at `6.17` and leaves at the crest near `10.73`. For ground below an actor, look for the highest `LeaveSolid` hit below their feet, then use `hitNormal` to check the slope. To find clearance overhead, look for the next `EnterSolid` hit. The scan can miss two crossings in one interval, so use shorter intervals when thin floors or small voids matter.

## Use the mesh in a renderer

Send `meshVertices` as positions and outward unit normals. Flatten `meshTriangles` into triples of zero-based indices. The winding is counterclockwise viewed from air, including around the inner walls of cavities. Vertex normals use central differences of the field with an edge-direction fallback when a derivative cannot be resolved.

Each grid axis has one more sample than cells. `extractClosedMesh` requires every boundary sample to lie in air. `extractMesh` can cut through rock for terrain patches. To join neighbouring patches at the same resolution, line up their samples along the common face. The tetrahedra on both sides share the same face diagonal, so the positions of the cut edges agree. At lattice samples that fall exactly on a surface, a small edge-relative inset keeps the resulting triangles distinct.

The mesh resolves the feature sizes captured by the lattice samples. Use finer cells for narrow arches and thin ledges. An extraction permits up to 1,000,000 lattice samples and 400,000 output triangles. It reports invalid bounds, unresolved coordinate precision and nonfinite lattice values as `LandformError`. The callback also needs to support the small offsets used to estimate normals.
