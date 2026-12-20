module RouteTests (tests) where

import Ametsuchi.Route
import Ametsuchi.Types (Pose (..), V3 (..), identity)
import Control.Monad (forM_, unless)

tests :: IO ()
tests = do
  polylineTests
  splineTests
  portalTests
  graphTests

polylineTests :: IO ()
polylineTests = do
  let waypoints = [V3 0 0 0, V3 0 3 4, V3 8 3 4]
  road <- expectRight (polyline OpenPath waypoints)
  assert "polyline length counts elevation" (near 13 (pathLength road))
  halfway <- frameAt road 2.5
  assert "slope station position" (nearPoint (V3 0 1.5 2) (framePosition halfway))
  assert "offsets follow the right and up of the slope"
    (nearPoint (V3 2 2.3 1.4) (pointAtOffset halfway (PathOffset 2 1)))
  corner <- frameAt road 5
  assert "an exact corner uses the next span" (nearPoint (V3 1 0 0) (frameForward corner))
  start <- frameAt road (-9)
  end <- frameAt road 100
  assert "open stations clamp at either end"
    (frameDistance start == 0 && frameDistance end == 13 && framePosition end == V3 8 3 4)
  assert "nonfinite station is refused" (samplePath road (0 / 0) == Nothing)

  let rectangle = [V3 0 0 0, V3 0 0 4, V3 3 0 4, V3 3 0 0]
  loop <- expectRight (polyline ClosedPath rectangle)
  repeated <- expectRight (polyline ClosedPath (rectangle ++ [V3 0 0 0]))
  assert "closing the loop adds the closing span only once" (pathLength loop == 14 && loop == repeated)
  beforeSeam <- frameAt loop (-1)
  atSeam <- frameAt loop 14
  assert "negative station wraps to the last span"
    (nearPoint (V3 1 0 0) (framePosition beforeSeam) && nearPoint (V3 (-1) 0 0) (frameForward beforeSeam))
  assert "a full lap samples the first span" (Just atSeam == samplePath loop 0)
  vertical <- expectRight (polyline OpenPath [V3 0 0 0, V3 0 4 0])
  verticalFrame <- frameAt vertical 2
  assert "a vertical path still has a right vector"
    (pointAtOffset verticalFrame (PathOffset 1 1) == V3 1 2 (-1))
  let small = [V3 0 0 0, V3 0 0 1, V3 1 0 1, V3 1 0 0]
  tinyLoop <- expectRight (polyline ClosedPath small)
  manyLaps <- frameAt tinyLoop (encodeFloat 1 1020)
  assert "wrapping a finite distance survives a huge number of laps" (frameDistance manyLaps == 0)

  assert "closed paths require three distinct consecutive waypoints"
    (polyline ClosedPath [V3 0 0 0, V3 0 0 1] == Left (TooFewWaypoints ClosedPath))
  assert "duplicate adjacent waypoints report the segment index"
    (polyline OpenPath [V3 0 0 0, V3 0 0 1, V3 0 0 1] == Left (CoincidentWaypoints 1))
  assert "nonfinite coordinates report the waypoint index"
    (polyline OpenPath [V3 0 0 0, V3 0 (1 / 0) 1] == Left (NonFiniteWaypoint 1))

splineTests :: IO ()
splineTests = do
  let bend = [V3 0 0 0, V3 0 0 4, V3 4 0 4]
  coarse <- expectRight (spline OpenPath 1 bend)
  turn <- expectRight (spline OpenPath 64 bend)
  assert "additional samples resolve length around a bend"
    (near 8 (pathLength coarse) && pathLength turn > 8.1)
  turnMiddle <- frameAt turn (pathLength turn / 2)
  let diagonal = sqrt 0.5
  assert "a spline goes through the authored corner with a shared tangent"
    (nearPoint (V3 0 0 4) (framePosition turnMiddle) &&
     nearPoint (V3 diagonal 0 diagonal) (frameForward turnMiddle))
  straight <- expectRight (spline OpenPath 64 [V3 0 0 0, V3 0 0 1, V3 0 0 9])
  station <- frameAt straight 6.8
  let V3 _ _ z = framePosition station
  assert "spline stations follow distance rather than parameter or waypoint count" (abs (z - 6.8) < 0.002)
  distant <- expectRight (spline OpenPath 48 [V3 1e15 0 0, V3 1e15 0 1, V3 1e15 0 3])
  assert "a large coordinate-space origin does not inflate spline length" (near 3 (pathLength distant))

  let loopPoints = [V3 0 0 0, V3 0 0 8, V3 4 4 8, V3 7 2 3, V3 5 5 (-2), V3 1 2 (-4)]
  loop <- expectRight (spline ClosedPath 48 loopPoints)
  let length' = pathLength loop
  before <- frameAt loop (length' - 1e-6)
  after <- frameAt loop 0
  assert "orientation stays continuous at the seam of a nonplanar spline"
    (all (< 1e-5) [ separation (axis before) (axis after) | axis <- [frameForward, frameRight, frameUp] ])
  forM_ [0 .. 100 :: Int] $ \step -> do
    frame <- frameAt loop (fromIntegral step / 100 * length')
    let forward = frameForward frame
        right = frameRight frame
        up = frameUp frame
    assert "loop frames stay orthonormal"
      (all (near 1 . separation (V3 0 0 0)) [forward, right, up] &&
       all (near 0) [dot forward right, dot forward up, dot right up])

  assert "a spline reports an undefined tangent at a hairpin"
    (spline OpenPath 32 [V3 0 0 0, V3 0 0 3, V3 0 0 1] == Left (UndefinedSplineTangent 1))
  assert "the spline resolution must be positive"
    (spline OpenPath 0 bend == Left (InvalidSplineResolution 0))

portalTests :: IO ()
portalTests = do
  gate <- expectRight (portal (Pose (V3 10 2 1) (pi / 2)) (Pose (V3 (-20) 6 30) pi) (Aperture 9 4))
  let start = V3 7 3 0
      end = V3 11 3 (-4)
  hit <- expectJust "swept portal crossing" (crossPortal gate start end)
  assert "the crossing is measured within the step" (near 0.75 (crossingFraction hit))
  assert "entry intersection respects the doorway yaw"
    (nearPoint (V3 10 3 (-3)) (crossingEntry hit))
  assert "the exit keeps lateral and vertical offsets"
    (nearPoint (V3 (-24) 7 30) (crossingExit hit))
  assert "movement left after the intersection is carried across"
    (nearPoint (V3 (-25) 7 29) (crossingEnd hit))
  assert "velocity uses the same change of direction"
    (nearPoint (V3 (-4) 0 (-4)) (mapPortalVector gate (V3 4 0 (-4))))
  let moved = mapPortalPose gate (Pose end 0)
  assert "mapping a pose moves both heading and position"
    (near (pi / 2) (yaw moved) && nearPoint (crossingEnd hit) (position moved))
  returned <- expectJust "reverse portal crossing"
    (crossPortal (reversePortal gate) (V3 (-25) 7 29) (V3 (-21) 7 33))
  assert "the reversed doorway returns to the source space"
    (nearPoint start (crossingEnd returned))

  opening <- expectRight (portal identity identity (Aperture 4 3))
  let feet = V3 1.5 0
      actor = Clearance 0.5 3
  assert "clearance may touch the jamb and lintel"
    (fmap crossingFraction (crossPortalWithClearance actor opening (feet (-1)) (feet 0)) == Just 1)
  assert "clearance includes the swept sideways position"
    (crossPortalWithClearance actor opening (V3 2 0 (-1)) (V3 2 0 1) == Nothing)
  assert "a backwards step or a step starting on the plane cannot cross"
    (crossPortal opening (feet 1) (feet (-1)) == Nothing &&
     crossPortal opening (feet 0) (feet 1) == Nothing)
  assert "a taller traveller does not fit"
    (not (fitsPortal (Clearance 0.5 3.1) opening))
  assert "invalid aperture and frame inputs report distinct errors"
    (portal identity identity (Aperture 0 1) == Left InvalidAperture &&
     portal identity (Pose (V3 0 0 0) (1 / 0)) (Aperture 4 3) == Left InvalidExitFrame)
  let maxStep = 1.6e308
  assert "a very long sweep preserves a finite fraction"
    (fmap crossingFraction (crossPortal opening (feet (-maxStep)) (feet maxStep)) == Just 0.5)

data Travel = Walk !Path | Door !Portal | Lift deriving (Eq, Show)

graphTests :: IO ()
graphTests = do
  road <- expectRight (polyline OpenPath [V3 0 0 0, V3 0 0 6])
  let arch = Pose (V3 0 0 6) 0
      landing = Pose (V3 20 2 6) (pi / 2)
      places = [Place "market" "town" identity, Place "arch" "town" arch, Place "quay" "canal" landing]
  gate <- expectRight (portal arch landing (Aperture 2 3))
  let links = [ Link "lift" "market" "quay" Lift
              , Link "towpath" "market" "arch" (Walk road)
              , Link "door" "arch" "quay" (Door gate)
              , Link "wait" "market" "market" Lift
              ]
      costs actor elevator link = case linkPayload link of
        Walk path -> Just (pathLength path / 2)
        Door door | fitsPortal actor door -> Just 1
                  | otherwise -> Nothing
        Lift | linkFrom link == linkTo link -> Just 0
             | otherwise -> elevator
  network <- expectRight (routeGraph places links)
  autoRoute <- expectRight (shortestRoute (costs (Clearance 0.4 1.8) (Just 8)) network "market" "quay")
  viaArch <- expectJust "short route through arch" autoRoute
  assert "route planning updates an expensive pending destination"
    (map linkId (routeLinks viaArch) == ["towpath", "door"] && near 4 (routeCost viaArch))
  assert "place and link identities survive graph construction"
    (fmap placeSpace (findPlace "quay" network) == Just "canal" &&
     fmap linkFrom (findLink "door" network) == Just "arch" &&
     map linkId (linksFrom "market" network) == ["lift", "towpath", "wait"])
  wider <- expectRight (shortestRoute (costs (Clearance 1.1 1.8) (Just 8)) network "market" "quay")
  assert "a traveller with wider clearance is routed to the lift"
    (fmap (map linkId . routeLinks) wider == Just ["lift"])
  assert "the graph distinguishes unreachable and unknown places"
    (shortestRoute (costs (Clearance 1.1 1.8) Nothing) network "market" "quay" == Right Nothing &&
     shortestRoute (costs (Clearance 0.4 1.8) (Just 8)) network "quay" "market" == Right Nothing &&
     shortestRoute (costs (Clearance 0.4 1.8) (Just 8)) network "market" "harbor" == Left (UnknownPlace "harbor"))
  assert "an empty itinerary is valid at the current place"
    (shortestRoute (costs (Clearance 0.4 1.8) Nothing) network "market" "market" ==
      Right (Just (Route "market" [] 0)))
  assert "link IDs and endpoints are checked"
    (routeGraph places (links ++ [Link "lift" "market" "quay" Lift]) == Left (DuplicateLink "lift") &&
     routeGraph places [Link "road" "market" "harbor" Lift] == Left (UnknownLinkEnd "road" "harbor"))
  assert "the graph rejects invalid cost data"
    (shortestRoute (const (Just (-1))) network "market" "quay" == Left (InvalidLinkCost "door"))

  tied <- expectRight (routeGraph places [Link "b" "market" "quay" (), Link "a" "market" "quay" ()])
  best <- expectRight (shortestRoute (const (Just 1)) tied "market" "quay")
  assert "parallel links with equal costs have deterministic order"
    (fmap (map linkId . routeLinks) best == Just ["a"])
  large <- expectRight (routeGraph places [Link "first" "market" "arch" (), Link "second" "arch" "quay" ()])
  assert "a connected route with a nonrepresentable cost is reported"
    (shortestRoute (const (Just 1.6e308)) large "market" "quay" == Left (RouteCostOverflow "market" "quay"))

frameAt :: Path -> Double -> IO PathFrame
frameAt path = expectJust "path frame" . samplePath path

near :: Double -> Double -> Bool
near expected actual = abs (expected - actual) < 1e-8

nearPoint :: V3 -> V3 -> Bool
nearPoint expected actual = separation expected actual < 1e-8

separation :: V3 -> V3 -> Double
separation (V3 x y z) (V3 a b c) =
  let delta = V3 (x - a) (y - b) (z - c)
  in sqrt (dot delta delta)

dot :: V3 -> V3 -> Double
dot (V3 x y z) (V3 a b c) = x * a + y * b + z * c

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure

expectJust :: String -> Maybe a -> IO a
expectJust label = maybe (fail label) pure
