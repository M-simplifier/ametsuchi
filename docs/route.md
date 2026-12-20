# Roads, portals and routes between places

Use `Ametsuchi.Route` to place scenery along a road, move a platform around a loop, or connect rooms that each have their own coordinates. Distances are in metres. The Y axis points up and positive yaw turns +Z toward +X.

## Place lanterns along a towpath

To place a lantern every two metres, author the road's centerline through a few waypoints. A station measures distance from the start. The lantern sits 1.2 metres to the right and 0.4 metres above the frame at its station.

```haskell
import Ametsuchi.Route
import Ametsuchi.Types (V3 (..))

marketRoad :: Either PathError Path
marketRoad = spline OpenPath 48 [V3 0 0 0, V3 4 1 4, V3 0 0 9, V3 0 0 12]

lanterns :: Either PathError [V3]
lanterns = do
  road <- marketRoad
  pure [ pointAtOffset frame (PathOffset 1.2 0.4)
       | station <- [2, 4 .. pathLength road]
       , Just frame <- [samplePath road station]
       ]

platformPosition :: Path -> Double -> Maybe V3
platformPosition rail seconds = framePosition <$> samplePath rail (3 * seconds)
```

`polyline` measures straight spans and uses the outgoing tangent at a corner. `spline` passes through the same waypoints with a continuous tangent where the path has a defined direction. Its second argument controls the number of samples per span used to approximate arc length. Compile the path when waypoints change, then reuse it for each movement update.

Open paths clamp stations at the endpoints. A `ClosedPath` joins the last waypoint to the first, so the same `platformPosition` can move a platform at about three metres per second for as many laps as needed. Negative stations wrap backwards. The sideways and up vectors turn with the path, including on vertical spans. On a closed spline the axes line up across the lap boundary.

## Cross into a room with different coordinates

An opening has a source pose and a destination pose. Place each origin at the middle of the threshold at floor height, with local +Z pointing in the direction of travel. A swept step crosses when it begins at local Z below zero and reaches the plane. The check uses the traveller's position at the plane, including the requested clearance on both sides and above their feet.

```haskell
import Ametsuchi.Route
import Ametsuchi.Types (Pose (..), V3 (..))

marketArch :: Either PortalError Portal
marketArch = portal
  (Pose (V3 0 0 12) 0)
  (Pose (V3 20 2 6) (pi / 2))
  (Aperture 2 3)

stepThrough :: Portal -> Clearance -> Pose -> V3 -> Maybe Pose
stepThrough arch actor previous proposed = do
  hit <- crossPortalWithClearance actor arch (position previous) proposed
  pure ((mapPortalPose arch previous) { position = crossingEnd hit })
```

`crossingExit` gives the threshold position in the destination space. `crossingEnd` also includes the rest of that frame's movement. Apply `mapPortalVector` to the traveller's velocity. Use `reversePortal` for the return direction if both sides have the same opening dimensions. Each crossing is a single traversal. The game can test the remaining segment against another portal or against destination collision geometry.

## Find an itinerary for a particular traveller

A graph gives each place a stable name and a pose in its own named space. Directed links carry your payload. Pass the path from `marketRoad` and the portal from `marketArch` to `marketNetwork` to connect the market to the quay. A lift can share the same destination as the arch.

```haskell
import Ametsuchi.Route
import Ametsuchi.Types (identity)

data Leg = Walk Path | Door Portal | Lift

marketNetwork :: Path -> Portal -> Either GraphError (RouteGraph Leg)
marketNetwork road arch = routeGraph
  [ Place "market" "town" identity
  , Place "arch" "town" (portalEntry arch)
  , Place "quay" "canal" (portalExit arch)
  ]
  [ Link "towpath" "market" "arch" (Walk road)
  , Link "door" "arch" "quay" (Door arch)
  , Link "lift" "market" "quay" Lift
  ]

tripToQuay :: Clearance -> Maybe Double -> RouteGraph Leg -> Either RouteError (Maybe (Route Leg))
tripToQuay traveller liftSeconds network = shortestRoute cost network "market" "quay"
  where
    cost link = case linkPayload link of
      Walk road -> Just (pathLength road / 2)
      Door arch | fitsPortal traveller arch -> Just 1
                | otherwise -> Nothing
      Lift -> liftSeconds
```

In this example the cost is seconds. A traveller who fits through the arch can walk there at two metres per second and cross in one second. Set `liftSeconds` to `Nothing` when the lift is unavailable. The search evaluates these costs for the current snapshot of the game. When availability or cost changes, search again from the traveller's current place. `Right Nothing` means the two known places cannot be connected under those rules.

To feed a `Float` engine, convert values at the boundary. For a position, use `V3 (realToFrac x) (realToFrac y) (realToFrac z)` at input and unpack the output components with `realToFrac :: Double -> Float`. Keep the same handedness and units across the conversion.
