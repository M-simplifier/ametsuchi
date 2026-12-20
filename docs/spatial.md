# Spatial queries

Build an `Index a` from world-space boxes in metres. The payload can be a part, an entity ID, a collider, or a handle to renderer data. Keep the index with the scene snapshot its boxes describe.

Use `queryInOrder box index` when the first of several simultaneous contacts should win in source order. It sorts only the matches. The ordinary `query` streams tree order without this sort.

## Pick a solid part on a segment

Place the segment endpoints at the camera and the farthest point you want to select. `raycast` calls your shape intersection function for candidates and stops visiting boxes that start beyond the earliest accepted hit.

```haskell
import Ametsuchi.Geometry (bounds, segmentHit)
import Ametsuchi.Spatial qualified as Spatial
import Ametsuchi.Types (Bounds, Key, Part (partId, purpose), Use (Solid), V3)

solidIndex :: [Part] -> Spatial.Index Part
solidIndex parts = Spatial.buildBy bounds (filter ((== Solid) . purpose) parts)

pickPart :: V3 -> V3 -> Spatial.Index Part -> Maybe (Spatial.Hit Key)
pickPart start end = Spatial.raycast start end testPart
  where
    testPart _ part = (\t -> Spatial.Hit t (partId part)) <$> segmentHit start end part
```

A hit parameter of `0` means the start of the segment, and `1` means its end. Use the closed interval passed to the callback to constrain an expensive shape test. To pick the nearest box itself, return `Spatial.Hit (Spatial.entryTime interval) value` from the callback. `along` returns all the boxes hit by a segment, which is useful when the game needs to inspect several targets.

## Keep moving platforms in their own index

Build the static scenery index when you load the level. `refit` computes each moving platform's next box and copies the enclosing boxes of the moving index in one pass.

```haskell
refreshPlatforms :: (Part -> Part) -> Spatial.Index Part -> Spatial.Index Part
refreshPlatforms advance = Spatial.refit update
  where
    update platform = let moved = advance platform in (bounds moved, moved)

contactCandidates :: Bounds -> Spatial.Index Part -> Spatial.Index Part -> [Part]
contactCandidates playerArea scenery platforms =
  Spatial.query playerArea scenery ++ Spatial.query playerArea platforms
```

For motion, pass a player box that encloses both ends of a linear translation and test the returned shapes against the actual trajectory. When objects spread far from their original groups, rebuild the moving index to recover spatial locality. `buildBy` also handles entities that need boxes derived from their own payloads.

## Choose the region to search

| Call | Candidates |
| --- | --- |
| `query box` | Boxes that overlap the closed box, including touching faces, edges, and corners |
| `queryXZ x z` | Boxes whose horizontal projections cover a point, at any height |
| `within point radius` | Boxes within a Euclidean radius of a point, measured to their closest points |
| `nearest point` | The closest box by the same distance, with distance zero inside a box |
| `queryFrustum planes` | Boxes that pass every inward-facing plane test |
| `indexBounds` | The envelope of the index, for actions such as framing a level |

For an inward plane `Plane normal offset`, its interior is `dot normal point + offset >= 0`. Pass the camera's six planes for frustum culling, or pass any set of planes for a convex region. Each plane checks its farthest corner independently, so the query can retain extra boxes near frustum edges.

The index orders finite corners per axis and keeps zero-thickness boxes and duplicates. A build or refit omits entries whose boxes contain non-finite coordinates. Bounds returned by `indexBounds` have ordered corners. A spatial query containing invalid coordinates, radius, or planes yields an empty result.

Enumeration queries follow the same tree order for a given index. Use a stable entity key when the game requires a particular ordering across different builds. Equal distances for `nearest` and equal accepted times for `raycast` select the first entry in build input order.

The tree splits around the median on the widest centroid axis and holds at most eight boxes in each leaf. Building takes at most `O(n log² n)` time, and refitting takes `O(n)` time. Queries use the enclosing boxes to skip branches. They can visit every entry in a scene with highly overlapping boxes or a search that covers the whole scene.
