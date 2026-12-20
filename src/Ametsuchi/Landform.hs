-- | Sculpt terrain as a continuous volume with caves, roofs and overhangs.
-- Work in a right-handed frame with Y up and coordinates in metres.
module Ametsuchi.Landform
  ( -- * Scalar fields
    Field, implicitField, sampleField, inside
  , sphere, box, capsule, tunnel, heightField, placeField
  , union, intersection, difference
  , smoothUnion, smoothIntersection, smoothDifference
  , normalAt
    -- * Column queries
  , Column (..), Crossing (..), SurfaceHit (..), ColumnError (..)
  , maxColumnSteps, columnSurfaces
    -- * Indexed meshes
  , Grid (..), GridSize (..), LandformError (..)
  , TerrainMesh (..), TerrainVertex (..), Triangle (..)
  , maxGridSamples, maxMeshTriangles, extractMesh, extractClosedMesh
    -- * Example terrain
  , seaCliff, seaCliffGrid
  ) where

import Ametsuchi.Landform.Field
import Ametsuchi.Landform.Mesh
import Ametsuchi.Types (Bounds (..), V3 (..))

-- | Sample upward at fixed X and Z. The bounds are world-space Y coordinates
-- and the step count is the number of intervals between them.
data Column = Column
  { columnX :: !Double
  , columnZ :: !Double
  , columnBottom :: !Double
  , columnTop :: !Double
  , columnSteps :: !Int
  } deriving (Eq, Show)

-- | Direction of a crossing as Y increases. Leaving solid usually marks a
-- floor or the top of the terrain. Entering solid can mark a cave ceiling.
data Crossing = EnterSolid | LeaveSolid deriving (Eq, Show)

data SurfaceHit = SurfaceHit
  { hitPosition :: !V3
  , hitNormal :: !(Maybe V3)
  , hitCrossing :: !Crossing
  } deriving (Eq, Show)

data ColumnError
  = InvalidColumn !Column
  | NonFiniteColumnSample !V3
  deriving (Eq, Show)

maxColumnSteps :: Int
maxColumnSteps = 16384

-- | Find sampled sign crossings, sorted from bottom to top. Each bracketed
-- crossing is refined by bisection. Choose the step spacing for the thinnest
-- floor or void of interest. A single tangency produces no crossing pair.
columnSurfaces :: Column -> Field -> Either ColumnError [SurfaceHit]
columnSurfaces column field
  | not (finitePoint (V3 x bottom z) && finite top && finite extent)
      || bottom >= top || steps <= 0 || steps > maxColumnSteps = Left (InvalidColumn column)
  | otherwise = do
      value <- sample bottom
      scan 1 bottom value []
  where
    Column x z bottom top steps = column
    extent = top - bottom
    step = extent / fromIntegral steps
    atHeight y = V3 x y z
    sample y
      | finite value = Right value
      | otherwise = Left (NonFiniteColumnSample point)
      where
        point = atHeight y
        value = sampleField field point

    scan index previous previousValue hits
      | index > steps = Right (reverse hits)
      | current <= previous = Left (InvalidColumn column)
      | otherwise = do
          value <- sample current
          if (previousValue < 0) == (value < 0)
            then scan (index + 1) current value hits
            else do
              contact <- bisect 36 previous previousValue current value
              let point = atHeight contact
                  crossing = if previousValue < 0 then LeaveSolid else EnterSolid
                  hit = SurfaceHit point (normalAt (0.125 * step) field point) crossing
                  updated = case hits of
                    older : rest | hitPosition older == point -> rest
                    _ -> hit : hits
              scan (index + 1) current value updated
      where
        current
          | index == steps = top
          | otherwise = bottom + extent * (fromIntegral index / fromIntegral steps)

    bisect :: Int -> Double -> Double -> Double -> Double -> Either ColumnError Double
    bisect remaining lo vlo hi vhi
      | vlo == 0 = Right lo
      | vhi == 0 = Right hi
      | remaining == 0 || mid == lo || mid == hi = Right mid
      | otherwise = do
          value <- sample mid
          if (value < 0) == (vlo < 0)
            then bisect (remaining - 1) mid value hi vhi
            else bisect (remaining - 1) lo vlo mid value
      where
        mid = lo + 0.5 * (hi - lo)

-- | A sculpted headland with a through-arch across its eastern spur. The
-- wet shelf sits near sea level at Y = -0.8. From positive Z one can look
-- through the aperture around X = 9 and see the seaward shoulder beyond.
seaCliff :: Field
seaCliff = smoothDifference 0.8 land arch
  where
    land = smoothIntersection 0.95 rock (implicitField bed)
    rock = smoothIntersection 1.35 coastline (heightField summit)
    coastline = implicitField (sampleField shoulders . weatheredPoint)
    shoulders = smoothUnion 1.55
      (implicitField (ellipse (-8.6) (-1.4) 15.7 11.2))
      (implicitField (ellipse 8.9 (-0.65) 12.6 7.4))

    ellipse centreX centreZ radiusX radiusZ (V3 x _ z) =
      let u = (x - centreX) / radiusX
          v = (z - centreZ) / radiusZ
      in (sqrt (u * u + v * v) - 1) * min radiusX radiusZ

    weatheredPoint (V3 x y z) =
      let layers = 0.28 * sin (2.4 * y + 0.16 * x + 0.12 * z)
                 + 0.17 * sin (4.1 * y - 0.1 * x)
          shelf = 0.83 * exp (-0.52 * (y + 1.2) * (y + 1.2))
          ribs = 0.33 * sin (0.43 * x + 0.24 * z) + 0.35 * sin (0.31 * y)
      in V3 (x + 0.16 * y + layers) y
            (z - (0.11 * y + layers + ribs + shelf) * tanh (0.38 * z))

    summit x z = 9.8 - 0.074 * x
      + 1.22 * sin (0.174 * x + 0.186 * z)
      + 0.58 * cos (0.327 * z - 0.09 * x)
      + 0.26 * sin (0.69 * x - 0.43 * z)

    bed (V3 x y z) = -4.65 + 0.24 * sin (0.24 * x + 0.37 * z) - y

    arch = implicitField $ \(V3 x y z) ->
      let centreX = 8.9 + 0.13 * z + 0.72 * sin (0.19 * z)
          centreY = 0.12 + 0.23 * sin (0.29 * z)
          flare = min 1.5 (0.016 * z * z)
          across = (x - centreX) / (4.2 + flare + 0.43 * sin (0.29 * z + 0.8))
          rise
            | y >= centreY = 6.05 + 0.23 * flare + 0.28 * sin (0.17 * z)
            | otherwise = 2.85 + 0.14 * flare
          above = (y - centreY) / rise
      in 4.2 * (sqrt (across * across + above * above) - 1)

-- | Default enclosing grid for the example, at roughly half-metre spacing.
seaCliffGrid :: Grid
seaCliffGrid = Grid (Bounds (V3 (-28) (-6) (-17)) (V3 25 15 15)) (GridSize 78 42 58)
