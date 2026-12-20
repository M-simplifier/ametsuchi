-- | One upright, yawed solid supplies the walkable top, the base to
-- support, and the volume that can block a line of sight. All queries
-- describe a pose; the application owns the move and when it commits.
module Ametsuchi.Placement
  ( Box, box, boxHeight, boxSurface, moveBox, standAt, boxGround
  , baseCorners, supportedBy, overlaps, boxPart, fromPart, boxHit
  ) where

import qualified Ametsuchi.Geometry as G
import qualified Ametsuchi.Ground as Ground
import Ametsuchi.Surface (Footprint(..), Surface(..), supports, surfaceHeight, toWorld)
import Ametsuchi.Types (Colour, Key, Part(Part), Pose(Pose), Shape(Block), Use(Solid), V3(..))
import Control.Monad (guard)

data Box k s a = Box !s !(Surface k s a) deriving (Eq, Show, Functor)

finite :: RealFloat s => s -> Bool
finite x = not (isInfinite x || isNaN x)

-- | Height and rectangular top. Width and depth on the surface are
-- half extents. Reject a height that vanishes at the supplied elevation.
box :: RealFloat s => s -> Surface k s a -> Maybe (Box k s a)
box h p = do
  guard (footprint p == Rectangle && h > 0 && halfWidth p > 0 && halfDepth p > 0)
  guard (all finite [h, centreX p, elevation p, centreZ p, angle p,
                     2 * halfWidth p, 2 * halfDepth p, elevation p - h])
  guard (elevation p - h < elevation p)
  pure (Box h p)

boxHeight :: Box k s a -> s
boxHeight (Box h _) = h

boxSurface :: Box k s a -> Surface k s a
boxSurface (Box _ p) = p

-- | Absolute top centre and yaw in radians. Preserves key, material and size.
moveBox :: RealFloat s => (s,s,s) -> s -> Box k s a -> Maybe (Box k s a)
moveBox (x,y,z) yaw (Box h p) =
  box h (p {centreX = x, elevation = y, centreZ = z, angle = yaw})

-- | Reserve a nonnegative rim (e.g. a foot radius) on every edge.
standAt :: RealFloat s => s -> s -> s -> Box k s a -> Maybe (s,s,s)
standAt rim x z (Box _ p) = do
  guard (rim >= 0 && supports (-rim) x z p)
  pure (x,elevation p,z)

-- | Compose the current top with a terrain using 'Ground.highest'.
boxGround :: RealFloat s => Box k s a -> Ground.Ground s
boxGround (Box _ p) = Ground.ground (\x z -> surfaceHeight x z p)

-- | In perimeter order, useful for inspecting placement on uneven terrain.
-- Four samples alone cannot establish support over a hole.
baseCorners :: Floating s => Box k s a -> [(s,s,s)]
baseCorners (Box h p) =
  [toWorld p (u,-h,w) | (u,w) <- [(-a,-b),(a,-b),(a,b),(-a,b)]]
 where
  a = halfWidth p
  b = halfDepth p

-- | Full base containment on a single convex horizontal support. Tolerance
-- in metres allows vertical error and expands both support half extents.
-- A box cannot support itself. For a stack test each adjacent pair.
supportedBy :: (Eq k, RealFloat s) => s -> Surface k s b -> Box k s a -> Bool
supportedBy tolerance p b =
  surfaceKey p /= surfaceKey (boxSurface b) &&
  tolerance >= 0 && all finite [tolerance,halfWidth p,halfDepth p] &&
  all (\(x,y,z) -> abs (elevation p-y) <= tolerance && supports tolerance x z p)
      (baseCorners b)

-- | Positive volume intersection. Flush faces are allowed. The two
-- in-plane axes of each rectangle suffice as separating axes.
overlaps :: RealFloat s => Box k s a -> Box j s b -> Bool
overlaps (Box h a) (Box d b) =
  elevation a - h < elevation b && elevation b - d < elevation a &&
  all inside (axes a ++ axes b)
 where
  axes p = [(cos t, -sin t), (sin t, cos t)] where t = angle p
  dot (x,z) (u,w) = x*u + z*w
  radius v p = halfWidth p * abs (dot v (cos t,-sin t)) +
               halfDepth p * abs (dot v (sin t,cos t))
    where t = angle p
  delta = (centreX a - centreX b, centreZ a - centreZ b)
  inside v = abs (dot v delta) < radius v a + radius v b

-- | Interpret the same box as an ordinary solid for meshes, spatial
-- indices and 'Ametsuchi.Observe' sight queries. Give it a scene key.
boxPart :: RealFloat s => Key -> Colour -> Box k s a -> Part
boxPart key colour (Box h p) = Part key key pose (Block size) colour Solid []
 where
  pose = Pose (V3 (f (centreX p)) (f (elevation p) - f h) (f (centreZ p))) (f (angle p))
  size = V3 (2 * f (halfWidth p)) (f h) (2 * f (halfDepth p))
  f = realToFrac

-- | Read the walkable volume of a solid block in a compiled world.
-- The material retains the source part, including its authoring metadata.
fromPart :: Part -> Maybe (Box Key Double Part)
fromPart part@(Part key _ (Pose (V3 x y z) yaw) (Block (V3 w h d)) _ Solid _) =
  box h (Surface key x (y+h) z (w/2) (d/2) yaw Rectangle part)
fromPart _ = Nothing

-- | First hit fraction of a closed line segment in [0,1]. Starts inside
-- return 0. Use the same analytic intersection as the compiled scene.
boxHit :: RealFloat s => (s,s,s) -> (s,s,s) -> Box k s a -> Maybe s
boxHit start end b = do
  a <- point start
  z <- point end
  realToFrac <$> G.segmentHit a z (boxPart "box" "#000000" b)
 where
  point (x,y,z) = V3 (realToFrac x) (realToFrac y) (realToFrac z) <$ guard (all finite [x,y,z])
