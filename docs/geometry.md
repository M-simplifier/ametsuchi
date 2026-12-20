# Geometry queries for placed parts

Import `Ametsuchi.Geometry` to query a `Part` produced by world compilation or to build its mesh. Coordinates are in metres with Y up. A pose locates the centre of the base. Positive yaw turns local +Z towards world +X.

| Shape | Footprint in local X and Z | Solid along local Y |
| --- | --- | --- |
| `Block (V3 w h d)` | Centred rectangle of width `w` and depth `d` | 0 through `h` |
| `Ramp (V3 w h d)` | Centred rectangle of width `w` and depth `d` | 0 through `h * (z / d + 1/2)` |
| `Roof (V3 w h d)` | Centred rectangle of width `w` and depth `d` | 0 through `h * (1 - 2 * abs z / d)`, with its ridge parallel to X |
| `Cylinder r h` | Centred disk of radius `r` | 0 through `h` |
| `Ball r` | Centred disk of radius `r` | Sphere of radius `r` centred at local `(0, r, 0)` |

`bounds part` encloses the analytic solid in its tight world-space axis-aligned box. For a scene index, use `Spatial.buildBy bounds parts` and `Spatial.along` to find candidate parts for a segment. `segmentHit` then tests each candidate's actual volume. Filter the parts by their `purpose` for the application's collision or visibility rules.

`topAt part x z` returns the highest world Y at a horizontal position, including positions on the footprint edge. `segmentHit start end part` returns the first fraction along the closed segment that touches the solid. This includes tangencies, endpoint contact, and a fraction of zero when the start is inside or on the surface. A zero-length segment tests its single point. Both queries return `Nothing` for a miss.

```haskell
import Ametsuchi.Geometry (segmentHit, topAt)
import Ametsuchi.Types

ramp :: Part
ramp = Part "ramp" "ramp" (Pose (V3 10 2 20) 0)
            (Ramp (V3 4 3 6)) "#8899aa" Solid []

-- >>> topAt ramp 10 20
-- Just 3.5
-- >>> segmentHit (V3 10 8 20) (V3 10 (-1) 20) ramp
-- Just 0.5
```

`triangles detail part` returns world-space triangles wound counterclockwise when viewed from outside. Every face is included, including the underside. Cylinder and ball rings clamp `detail` to 3 through 64 sides. The ball uses half that many latitude bands rounded up, with a minimum of two. The curved meshes are inscribed in their analytic solids and the polyhedral meshes follow their planar faces. Tessellation does not change the query results.

Geometry uses `Double` coordinates with finite poses and positive, finite dimensions. Choose scales where world coordinates preserve the relevant dimensions and intermediate values stay representable. The rectangular queries snap points just outside a face within a few units of rounding error from placement. Near a radial tangency or endpoint contact, the radial test decides inclusion using exact arithmetic on the represented local coordinates and returns the fraction as a `Double`.
