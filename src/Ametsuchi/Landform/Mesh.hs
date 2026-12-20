module Ametsuchi.Landform.Mesh
  ( Grid (..), GridSize (..), LandformError (..)
  , TerrainMesh (..), TerrainVertex (..), Triangle (..)
  , maxGridSamples, maxMeshTriangles
  , extractMesh, extractClosedMesh
  ) where

import Ametsuchi.Landform.Field (Field, finite, normalAt, sampleField, unitVector)
import Ametsuchi.Types (Bounds (..), V3 (..), minus)
import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, freeze, newArray_, writeArray)
import Data.Array.Unboxed qualified as U
import Data.Map.Strict qualified as Map

-- | Number of cells along X, Y and Z. There is one more sample than cells
-- along each axis.
data GridSize = GridSize !Int !Int !Int deriving (Eq, Show)

-- | A regular sampling grid over world-space bounds.
data Grid = Grid !Bounds !GridSize deriving (Eq, Show)

data LandformError
  = InvalidGridBounds !Bounds
  | InvalidGridSize !GridSize
  | GridSampleLimitExceeded !Integer
  | GridCannotResolve
  | NonFiniteSample !V3
  | BoundaryNotAir !V3
  | MeshTriangleLimitExceeded
  deriving (Eq, Show)

data TerrainVertex = TerrainVertex
  { vertexPosition :: !V3
  , vertexNormal :: !V3
  } deriving (Eq, Show)

-- | Zero-based vertex indices, counterclockwise as seen from air.
data Triangle = Triangle !Int !Int !Int deriving (Eq, Show)

data TerrainMesh = TerrainMesh
  { meshVertices :: ![TerrainVertex]
  , meshTriangles :: ![Triangle]
  } deriving (Eq, Show)

-- | Per extraction, inclusive of the boundary samples.
maxGridSamples :: Int
maxGridSamples = 1000000

-- | Per extraction, checked as triangles are emitted.
maxMeshTriangles :: Int
maxMeshTriangles = 400000

-- | Extract an indexed isosurface inside the grid. A surface crossing the
-- bounds ends there. Adjacent grids with identical samples and cell layout
-- on the common face can share the seam positions.
extractMesh :: Grid -> Field -> Either LandformError TerrainMesh
extractMesh = extract AllowOpen

-- | Extract a closed indexed isosurface. All samples on the boundary must
-- be strictly in air. Tetrahedral interpolation and shared edge indices
-- give a watertight mesh of the sampled solid, which may have cavities or
-- multiple components.
extractClosedMesh :: Grid -> Field -> Either LandformError TerrainMesh
extractClosedMesh = extract RequireAirBoundary

data Boundary = AllowOpen | RequireAirBoundary deriving Eq

data Lattice = Lattice
  !GridSize !(U.UArray Int Double) !(U.UArray Int Double) !(U.UArray Int Double)
  !Double -- Normal sampling step.

makeLattice :: Grid -> Either LandformError Lattice
makeLattice (Grid bounds@(Bounds (V3 lx ly lz) (V3 hx hy hz)) size@(GridSize nx ny nz))
  | not (validAxis lx hx && validAxis ly hy && validAxis lz hz) =
      Left (InvalidGridBounds bounds)
  | nx <= 0 || ny <= 0 || nz <= 0 = Left (InvalidGridSize size)
  | count > toInteger maxGridSamples = Left (GridSampleLimitExceeded count)
  | otherwise = do
      xs <- axis lx hx nx
      ys <- axis ly hy ny
      zs <- axis lz hz nz
      pure (Lattice size xs ys zs (min (step lx hx nx) (min (step ly hy ny) (step lz hz nz))))
  where
    count = (toInteger nx + 1) * (toInteger ny + 1) * (toInteger nz + 1)
    validAxis lo hi = finite lo && finite hi && lo < hi && finite (hi - lo)
    step lo hi n = (hi - lo) / fromIntegral n * 0.125
    axis lo hi n
      | all resolved (zip coordinates (drop 1 coordinates)) =
          Right (U.listArray (0, n) coordinates)
      | otherwise = Left GridCannotResolve
      where
        coordinates = [interpolate lo hi (fromIntegral i / fromIntegral n) | i <- [0 .. n - 1]] ++ [hi]
        resolved (a, b) =
          let nearA = interpolate a b edgeInset
              nearB = interpolate a b (1 - edgeInset)
          in a < nearA && nearA < nearB && nearB < b

gridIndices :: GridSize -> Int -> (Int, Int, Int)
gridIndices (GridSize nx ny _) index = (x, y, z)
  where
    (row, x) = index `quotRem` (nx + 1)
    (z, y) = row `quotRem` (ny + 1)

gridPoint :: Lattice -> Int -> V3
gridPoint (Lattice size xs ys zs _) index = V3 (xs U.! x) (ys U.! y) (zs U.! z)
  where
    (x, y, z) = gridIndices size index

sampleGrid :: forall s. Boundary -> Lattice -> Field -> ST s (Either LandformError (U.UArray Int Double))
sampleGrid boundary lattice@(Lattice size@(GridSize nx ny nz) _ _ _ _) field = do
  samples <- newArray_ (0, count - 1) :: ST s (STUArray s Int Double)
  let fill index
        | index == count = Right <$> freeze samples
        | not (finite value) = pure (Left (NonFiniteSample point))
        | boundary == RequireAirBoundary && value <= 0 && onBoundary index =
            pure (Left (BoundaryNotAir point))
        | otherwise = writeArray samples index value >> fill (index + 1)
        where
          point = gridPoint lattice index
          value = sampleField field point
  fill 0
  where
    count = (nx + 1) * (ny + 1) * (nz + 1)
    onBoundary index = x == 0 || x == nx || y == 0 || y == ny || z == 0 || z == nz
      where
        (x, y, z) = gridIndices size index

data Surface = Surface !Lattice !(U.UArray Int Double) !Field

data Build = Build
  { indices :: !(Map.Map (Int, Int) Int)
  , nextVertex :: !Int
  , triangleCount :: !Int
  , vertices :: ![TerrainVertex]
  , triangles :: ![Triangle]
  }

extract :: Boundary -> Grid -> Field -> Either LandformError TerrainMesh
extract boundary grid field = do
  lattice@(Lattice (GridSize nx ny nz) _ _ _ _) <- makeLattice grid
  samples <- runST (sampleGrid boundary lattice field)
  let surface = Surface lattice samples field
      strideY = nx + 1
      strideZ = strideY * (ny + 1)
      slice build z = foldM (row z) build [0 .. ny - 1]
      row z build y = foldM (cube (z * strideZ + y * strideY)) build [0 .. nx - 1]
      cube base build x = cutCube surface strideY strideZ (base + x) build
  result <- foldM slice (Build Map.empty 0 0 [] []) [0 .. nz - 1]
  pure (TerrainMesh (reverse (vertices result)) (reverse (triangles result)))

data Corner = Corner !Int !Double

solid :: Corner -> Bool
solid (Corner _ value) = value < 0

cutCube :: Surface -> Int -> Int -> Int -> Build -> Either LandformError Build
cutCube surface@(Surface _ samples _) dy dz base build
  | all ((== firstInSolid) . (< 0)) [b, c, d, e, f, g, h] = Right build
  | otherwise = do
      -- These six positively oriented Kuhn tetrahedra use the same diagonal
      -- on each shared cube face. Their internal diagonals share indices too.
      step1 <- cutTetra surface a000 a100 a110 a111 build
      step2 <- cutTetra surface a000 a101 a100 a111 step1
      step3 <- cutTetra surface a000 a110 a010 a111 step2
      step4 <- cutTetra surface a000 a010 a011 a111 step3
      step5 <- cutTetra surface a000 a001 a101 a111 step4
      cutTetra surface a000 a011 a001 a111 step5
  where
    a = samples U.! base
    b = samples U.! (base + 1)
    c = samples U.! (base + dy)
    d = samples U.! (base + dy + 1)
    e = samples U.! (base + dz)
    f = samples U.! (base + dz + 1)
    g = samples U.! (base + dz + dy)
    h = samples U.! (base + dz + dy + 1)
    firstInSolid = a < 0
    a000 = Corner base a
    a100 = Corner (base + 1) b
    a010 = Corner (base + dy) c
    a110 = Corner (base + dy + 1) d
    a001 = Corner (base + dz) e
    a101 = Corner (base + dz + 1) f
    a011 = Corner (base + dz + dy) g
    a111 = Corner (base + dz + dy + 1) h

cutTetra :: Surface -> Corner -> Corner -> Corner -> Corner -> Build -> Either LandformError Build
cutTetra surface a b c d build = case (sameSide b, sameSide c, sameSide d) of
  (True, True, True) -> Right build
  (False, False, False) -> cap a b c d
  (False, True, True) -> cap b a d c
  (True, False, True) -> cap c d a b
  (True, True, False) -> cap d c b a
  (True, False, False) -> quad a b c d
  (False, True, False) -> quad a c d b
  (False, False, True) -> quad a d b c
  where
    sameSide corner = solid corner == solid a

    -- The permutations above preserve tetrahedron orientation. In a cap the
    -- first corner is alone on its side. In a quad the first pair share a side.
    cap p q r s = do
      (pq, one) <- cutEdge surface p q build
      (pr, two) <- cutEdge surface p r one
      (ps, three) <- cutEdge surface p s two
      emit (oriented p pq pr ps) three

    quad p q r s = do
      (pr, one) <- cutEdge surface p r build
      (ps, two) <- cutEdge surface p s one
      (qs, three) <- cutEdge surface q s two
      (qr, four) <- cutEdge surface q r three
      emit (oriented p pr ps qs) four >>= emit (oriented p pr qs qr)

    oriented corner i j k
      | solid corner = Triangle i j k
      | otherwise = Triangle i k j

emit :: Triangle -> Build -> Either LandformError Build
emit !triangle build
  | triangleCount build == maxMeshTriangles = Left MeshTriangleLimitExceeded
  | otherwise = Right build
      { triangleCount = triangleCount build + 1
      , triangles = triangle : triangles build
      }

cutEdge :: Surface -> Corner -> Corner -> Build -> Either LandformError (Int, Build)
cutEdge surface@(Surface lattice@(Lattice _ _ _ _ normalStep) _ field)
  first@(Corner a av) second@(Corner b bv) build
  | b < a = cutEdge surface second first build
  | otherwise = case Map.lookup key (indices build) of
      Just existing -> Right (existing, build)
      Nothing -> case normalAt normalStep field point <|> unitVector towardAir of
        Nothing -> Left GridCannotResolve
        Just normal ->
          let !vertex = TerrainVertex point normal
          in Right (index, build
            { indices = Map.insert key index (indices build)
            , nextVertex = index + 1
            , vertices = vertex : vertices build
            })
  where
    key = (a, b)
    index = nextVertex build
    from = gridPoint lattice a
    to = gridPoint lattice b
    point = interpolatePoint from to (edgeFraction av bv)
    towardAir
      | av < 0 = minus to from
      | otherwise = minus from to

-- When a sample lies exactly on zero, put the intersection a tiny distance
-- down each incident edge. This gives zero samples one consistent (air)
-- side and keeps incident triangles from collapsing or touching only at a
-- grid vertex. Use an edge-relative inset so it scales with the grid.
edgeInset :: Double
edgeInset = 0.00001

edgeFraction :: Double -> Double -> Double
edgeFraction a b = max edgeInset (min (1 - edgeInset) fraction)
  where
    da = abs a
    db = abs b
    largest = max da db
    start = da / largest
    end = db / largest
    fraction = start / (start + end)

interpolate :: Double -> Double -> Double -> Double
interpolate a b t = a + t * (b - a)

interpolatePoint :: V3 -> V3 -> Double -> V3
interpolatePoint (V3 ax ay az) (V3 bx by bz) t =
  V3 (interpolate ax bx t) (interpolate ay by t) (interpolate az bz t)
