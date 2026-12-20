module LandformTests (tests) where

import Ametsuchi.Landform
import Ametsuchi.Types (Bounds (..), Pose (..), V3 (..), minus)
import Control.Monad (unless)
import Data.Array qualified as Array
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

tests :: IO ()
tests = do
  fieldTests
  columnTests
  meshTests
  clipTests
  limitTests
  cliffTests

assert :: String -> Bool -> IO ()
assert description condition = unless condition (fail description)

expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure

close :: Double -> Double -> Double -> Bool
close tolerance expected actual = abs (expected - actual) <= tolerance

origin :: V3
origin = V3 0 0 0

fieldTests :: IO ()
fieldTests = do
  let ball = sphere origin 2
      block = box (Bounds (V3 (-1) (-2) (-3)) (V3 1 2 3))
      drill = capsule (V3 0 (-4) 0) (V3 0 4 0) 1
      bend = tunnel 1 (origin :| [V3 0 0 4, V3 4 0 4])
      shifted = placeField (Pose (V3 5 0 0) (pi / 2)) (sphere (V3 0 0 2) 1)
      ground = heightField (\x z -> 2 * x - z)
  assert "sphere metres and strict interior"
    (sampleField ball (V3 3 4 0) == 3 && inside ball origin && not (inside ball (V3 2 0 0)))
  assert "box analytic corner distance and interior depth"
    (close 1e-12 (sqrt 5) (sampleField block (V3 2 4 0)) && sampleField block origin == -1)
  assert "capsule joins a cylinder and round caps"
    (sampleField drill (V3 2 0 0) == 1 && sampleField drill (V3 0 6 0) == 1)
  assert "polyline tunnel bends without filling its convex hull"
    (inside bend (V3 0.5 0 3.5) && inside bend (V3 3.5 0 4.5) && not (inside bend (V3 3 0 1)))
  assert "coincident capsule endpoints and single-knot tunnel give spheres"
    (all (\p -> sampleField (sphere origin 2) p == sampleField (capsule origin origin 2) p
          && sampleField (sphere origin 2) p == sampleField (tunnel 2 (origin :| [])) p)
      [origin, V3 3 4 0, V3 2 0 0])
  assert "positive yaw rotates +Z into +X"
    (inside shifted (V3 7 0 0) && not (inside shifted (V3 3 0 0)))
  assert "height field is solid below the surface"
    (sampleField ground (V3 2 3 2) == 1 && inside ground (V3 2 1 2))

  let edge = V3 1 (sqrt 3) 0
  assert "CSG union and intersection select the solid regions"
    (inside (union ball drill) origin && inside (intersection ball drill) origin
      && inside (union ball drill) (V3 0 3 0) && not (inside (intersection ball drill) (V3 0 3 0)))
  assert "difference clears the tunnel and leaves the surrounding wall"
    (not (inside (difference ball drill) origin) && inside (difference ball drill) (V3 1.5 0 0))
  assert "smooth carving rounds the rim and has a sharp zero-width limit"
    (sampleField (smoothDifference 0.8 ball drill) edge > 0.19
      && sampleField (smoothDifference 0 ball drill) edge == sampleField (difference ball drill) edge
      && sampleField (smoothDifference 0.8 ball drill) (V3 0 0 3) == sampleField (difference ball drill) (V3 0 0 3))
  case normalAt 0.001 ball (V3 3 4 0) of
    Just (V3 x y z) -> assert "central differences estimate the known sphere normal"
      (close 1e-8 0.6 x && close 1e-8 0.8 y && z == 0)
    Nothing -> fail "sphere has a normal away from its centre"
  assert "a flat gradient and invalid step have no normal"
    (normalAt 0.1 (implicitField (const 0)) origin == Nothing
      && normalAt 0 ball (V3 2 0 0) == Nothing)

columnTests :: IO ()
columnTests = do
  let shell = difference (sphere origin 3) (sphere origin 1)
      query = Column 0 0 (-4.3) 4.8 23
  hits <- expectRight (columnSurfaces query shell)
  assert "column finds the outer surface, cave floor, ceiling and crest in order"
    (map hitCrossing hits == [EnterSolid, LeaveSolid, EnterSolid, LeaveSolid]
      && and (zipWith (\y hit -> close 1e-9 y (heightOf (hitPosition hit))) [-3, -1, 1, 3] hits)
      && map (fmap heightOf . hitNormal) hits == map Just [-1, 1, -1, 1])
  flat <- expectRight (columnSurfaces (Column 0 0 (-1) 1 2) (heightField (\_ _ -> 0)))
  assert "an aligned lattice zero produces one contact at the exact height"
    (flat == [SurfaceHit origin (Just (V3 0 1 0)) LeaveSolid])
  touched <- expectRight (columnSurfaces (Column 0 0 (-1) 1 2)
    (implicitField (\(V3 _ y _) -> negate (abs y))))
  assert "a tangency inside the solid does not produce duplicate contacts" (null touched)
  assert "column rejects invalid steps"
    (case columnSurfaces (query { columnSteps = maxColumnSteps + 1 }) shell of
      Left (InvalidColumn _) -> True
      _ -> False)
  assert "column rejects nonfinite samples encountered during bisection"
    (case columnSurfaces (Column 0 0 (-1) 1 1) (implicitField badMiddle) of
      Left (NonFiniteColumnSample point) -> point == origin
      _ -> False)
  where
    badMiddle (V3 _ y _) = if y == 0 then 0 / 0 else y

heightOf :: V3 -> Double
heightOf (V3 _ y _) = y

testBounds :: Bounds
testBounds = Bounds (V3 (-3) (-3) (-3)) (V3 3 3 3)

meshTests :: IO ()
meshTests = do
  let grid = Grid testBounds (GridSize 18 18 18)
      ball = sphere origin 2
  mesh <- expectRight (extractClosedMesh grid ball)
  inspectClosed "sphere with zero samples on the lattice" 2 mesh
  let points = positions mesh
      radius = sqrt . (\v -> dot v v)
      faces = map (faceGeometry points) (meshTriangles mesh)
      volume = sum [dot a (cross b c) / 6 | (a, b, c) <- faces]
  assert "sphere mesh geometry stays within the cell approximation of radius two"
    (all (close 0.04 2 . radius . vertexPosition) (meshVertices mesh))
  assert "triangle winding points outward on every sphere face"
    (all (\(a, b, c) -> dot a (cross (minus b a) (minus c a)) > 0) faces)
  assert "sphere mesh encloses the expected independent analytic volume"
    (close 1.2 (4 * pi * 8 / 3) volume)
  assert "sphere normals are unit vectors pointing radially outward"
    (all (\(TerrainVertex p n) -> close 1e-10 1 (radius n) && dot p n > 0.999 * radius p)
      (meshVertices mesh))
  assert "identical extraction produces identical vertex and face ordering"
    (extractClosedMesh grid ball == Right mesh)

  let cavity = difference (sphere origin 2.2) (sphere origin 0.9)
  hollow <- expectRight (extractClosedMesh grid cavity)
  inspectClosed "sphere shell with an enclosed cavity" 4 hollow
  let shellFaces = map (faceGeometry (positions hollow)) (meshTriangles hollow)
      facesInside = filter (\(a, b, c) -> all ((< 1.1) . radius) [a, b, c]) shellFaces
  assert "cavity triangle winding points into the empty chamber"
    (not (null facesInside) && all (\(a, b, c) -> dot a (cross (minus b a) (minus c a)) < 0) facesInside)

clipTests :: IO ()
clipTests = do
  let field = heightField (\_ z -> 0.3 + 0.2 * z)
      leftGrid = Grid (Bounds (V3 (-2) (-2) (-1)) (V3 0 2 1)) (GridSize 4 6 5)
      rightGrid = Grid (Bounds (V3 0 (-2) (-1)) (V3 2 2 1)) (GridSize 4 6 5)
  leftMesh <- expectRight (extractMesh leftGrid field)
  rightMesh <- expectRight (extractMesh rightGrid field)
  let leftSeam = seam leftMesh
      rightSeam = seam rightMesh
  assert "adjacent clipped patches share the same seam edges in world space"
    (not (Set.null leftSeam) && leftSeam == rightSeam)
  assert "closed extraction rejects an open heightfield"
    (case extractClosedMesh leftGrid field of
      Left (BoundaryNotAir _) -> True
      _ -> False)
  where
    seam mesh = Set.fromList
      [ sortPair (a, b)
      | triangle <- meshTriangles mesh
      , let (p, q, r) = faceGeometry points triangle
      , (a, b) <- [(p, q), (q, r), (r, p)]
      , atSeam a && atSeam b
      ]
      where
        points = positions mesh
    atSeam (V3 x _ _) = x == 0

limitTests :: IO ()
limitTests = do
  let tooLarge = maxBound :: Int
      empty = implicitField (const 1)
      invalidBounds = Bounds (V3 1 0 0) (V3 0 1 1)
      far = 4503599627370496
      lowPrecision = Bounds (V3 far 0 0) (V3 (far + 4) 1 1)
      denseGrid = Grid (Bounds origin (V3 33 33 33)) (GridSize 33 33 33)
      oscillating = implicitField (\(V3 x y z) -> cos (pi * x) * cos (pi * y) * cos (pi * z))
  assert "sample budget is checked before allocation or overflow"
    (extractMesh (Grid testBounds (GridSize tooLarge 1 1)) empty
      == Left (GridSampleLimitExceeded ((toInteger tooLarge + 1) * 4)))
  assert "grid dimensions and resolvable coordinates are validated"
    (extractMesh (Grid testBounds (GridSize 0 1 1)) empty == Left (InvalidGridSize (GridSize 0 1 1))
      && extractMesh (Grid invalidBounds (GridSize 1 1 1)) empty == Left (InvalidGridBounds invalidBounds)
      && extractMesh (Grid lowPrecision (GridSize 1 1 1)) empty == Left GridCannotResolve)
  assert "closed extraction treats even exact zero on the boundary as a violation"
    (case extractClosedMesh (Grid testBounds (GridSize 2 2 2)) (implicitField (\(V3 x _ _) -> x + 3)) of
      Left (BoundaryNotAir (V3 (-3) (-3) (-3))) -> True
      _ -> False)
  assert "mesh reports the specific nonfinite sample position"
    (extractMesh (Grid testBounds (GridSize 2 2 2))
      (implicitField (\(V3 x _ _) -> if x == 0 then 1 / 0 else 1))
      == Left (NonFiniteSample (V3 0 (-3) (-3))))
  assert "air across the entire grid produces an empty mesh"
    (extractClosedMesh (Grid testBounds (GridSize 1 1 1)) empty == Right (TerrainMesh [] []))
  assert "output budget stops a highly oscillatory field within the sample budget"
    (extractMesh denseGrid oscillating == Left MeshTriangleLimitExceeded)

cliffTests :: IO ()
cliffTests = do
  let archCentre z = V3 9 2 z
  assert "daylight has an unbroken line through the coastal spur"
    (all ((> 0) . sampleField seaCliff . archCentre) [-14, -13.75 .. 14])
  assert "rock forms both piers and a roof above the arch"
    (all (inside seaCliff) [V3 2 2 0, V3 15 2 0, V3 9 8 0])
  mesh <- expectRight (extractClosedMesh seaCliffGrid seaCliff)
  inspectClosed "sea-cliff mesh with a through-arch" 0 mesh

inspectClosed :: String -> Int -> TerrainMesh -> IO ()
inspectClosed description expectedEuler mesh = do
  let faces = meshTriangles mesh
      verts = meshVertices mesh
      count = length verts
      edges = concatMap faceEdges faces
      used = concatMap (\(a, b) -> [a, b]) edges
      degrees :: Map.Map (Int, Int) (Int, Int)
      degrees = Map.fromListWith (\(c, s) (d, t) -> (c + d, s + t))
        [(sortPair (a, b), (1, if a < b then 1 else -1)) | (a, b) <- edges]
      points = positions mesh
      finite x = not (isNaN x || isInfinite x)
  assert (description ++ " has faces with valid indices")
    (not (null faces) && all (\i -> i >= 0 && i < count) used)
  assert (description ++ " has matching indices and opposite winding on every shared edge")
    (all (== (2, 0)) (Map.elems degrees) && Set.size (Set.fromList used) == count)
  let euler = count - Map.size degrees + length faces
  assert (description ++ " has Euler characteristic " ++ show euler ++ ", expected " ++ show expectedEuler)
    (euler == expectedEuler)
  assert (description ++ " has nondegenerate faces and shared vertices")
    (Set.size (Set.fromList (map vertexPosition verts)) == count
      && all (hasArea . faceGeometry points) faces)
  assert (description ++ " has finite unit normals")
    (all (\(TerrainVertex _ n@(V3 x y z)) -> all finite [x, y, z] && close 1e-10 1 (dot n n)) verts)
  where
    hasArea (a, b, c) = let area = cross (minus b a) (minus c a) in dot area area > 0

faceEdges :: Triangle -> [(Int, Int)]
faceEdges (Triangle a b c) = [(a, b), (b, c), (c, a)]

positions :: TerrainMesh -> Array.Array Int V3
positions mesh = Array.listArray (0, length verts - 1) (map vertexPosition verts)
  where
    verts = meshVertices mesh

faceGeometry :: Array.Array Int V3 -> Triangle -> (V3, V3, V3)
faceGeometry points (Triangle a b c) = (points Array.! a, points Array.! b, points Array.! c)

sortPair :: Ord a => (a, a) -> (a, a)
sortPair (a, b)
  | a <= b = (a, b)
  | otherwise = (b, a)

dot :: V3 -> V3 -> Double
dot (V3 x y z) (V3 a b c) = x * a + y * b + z * c

cross :: V3 -> V3 -> V3
cross (V3 x y z) (V3 a b c) = V3 (y * c - z * b) (z * a - x * c) (x * b - y * a)
