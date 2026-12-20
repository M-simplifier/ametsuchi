-- | A game can author walkable surfaces and their motion without converting
-- the rest of its world to an interchange format. Coordinates are half extents
-- at the top surface. Angles are in radians; +Z turns toward +X.
module Ametsuchi.Surface
  ( Footprint(..), Surface(..), Motion(..), flat, toLocal, toWorld
  , supports, surfaceHeight, nearestBelow, follow, paintSurface
  , Region, region, layers, sampleRegion, mapRegion, filterRegion, moveRegion
  ) where

import qualified Data.List as List

data Footprint = Rectangle | Ellipse deriving (Eq, Ord, Show, Read)

data Surface key s a = Surface
  { surfaceKey :: !key
  , centreX :: !s, elevation :: !s, centreZ :: !s
  , halfWidth :: !s, halfDepth :: !s, angle :: !s
  , footprint :: !Footprint, material :: a
  } deriving (Eq, Show, Functor)

-- | Author a horizontal patch with its centre on the walkable plane.
flat :: Num s => k -> (s,s,s) -> (s,s) -> Footprint -> a -> Surface k s a
flat k (x,y,z) (w,d) = Surface k x y z w d 0

toLocal :: Floating s => Surface k s a -> (s,s,s) -> (s,s,s)
toLocal p (x,y,z) = (c*dx - s*dz, y-elevation p, s*dx + c*dz)
  where
    dx = x-centreX p
    dz = z-centreZ p
    c = cos (angle p)
    s = sin (angle p)

toWorld :: Floating s => Surface k s a -> (s,s,s) -> (s,s,s)
toWorld p (u,v,w) = (centreX p + (c*u+s*w), elevation p+v, centreZ p + (c*w-s*u))
  where
    c = cos (angle p)
    s = sin (angle p)

-- | Positive padding expands both radii. Negative padding can reserve a rim.
supports :: (Ord s, Floating s) => s -> s -> s -> Surface k s a -> Bool
supports margin x z p = halfWidth p > 0 && halfDepth p > 0 &&
  w > 0 && d > 0 && abs dx <= w && abs dz <= d &&
  (footprint p == Rectangle || u*u + v*v <= 1)
  where
    w = halfWidth p + margin
    d = halfDepth p + margin
    (dx,_,dz) = toLocal p (x,elevation p,z)
    u = dx/w
    v = dz/d

surfaceHeight :: (Ord s, Floating s) => s -> s -> Surface k s a -> Maybe s
surfaceHeight x z p = if supports 0 x z p then Just (elevation p) else Nothing

-- | Highest support at or below a point, retaining the first in a tie.
nearestBelow :: (Ord s, Floating s) => s -> (s,s,s) -> [Surface k s a] -> Maybe (Surface k s a)
nearestBelow margin (x,y,z) = List.foldl' pick Nothing
  where
    pick best p | elevation p <= y && maybe True ((< elevation p) . elevation) best
                , supports margin x z p = Just p
                | otherwise = best

data Motion s = Motion { landing :: !(s,s,s), velocity :: !(s,s,s) }
  deriving (Eq, Show)

-- | Carry a remembered local contact to another frame of the same support.
-- Time is in seconds. Never estimate a velocity between unrelated identities.
follow :: (Eq k, RealFloat s) => s -> Surface k s a -> Surface k s b -> (s,s,s) -> Maybe (Motion s)
follow dt a b localPoint
  | dt > 0 && not (isInfinite dt) && surfaceKey a == surfaceKey b =
      Just (Motion (toWorld b localPoint) (dx/dt,dy/dt,dz/dt))
  | otherwise = Nothing
  where
    -- Difference of two rotations in the midpoint frame. A small
    -- displacement survives even if both world positions round identically.
    (u,_,w) = localPoint
    mid = angle a/2 + angle b/2
    chord = 2 * sin (angle b/2 - angle a/2)
    dx = (centreX b - centreX a) + chord * (cos mid*w - sin mid*u)
    dy = elevation b - elevation a
    dz = (centreZ b - centreZ a) - chord * (cos mid*u + sin mid*w)

paintSurface :: (a -> b) -> Surface k s a -> Surface k s b
paintSurface = fmap

-- | A region samples a stack of authored layers at a single game-defined instant.
-- The input may include weather, an inventory or a local clock. Layers preserve
-- source order, including coincident surfaces.
newtype Region t a = Region { sampleRegion :: t -> [a] }

instance Functor (Region t) where
  fmap f (Region a) = Region (map f . a)

instance Semigroup (Region t a) where
  Region a <> Region b = Region (\t -> a t ++ b t)

instance Monoid (Region t a) where
  mempty = Region (const [])

region :: (t -> [a]) -> Region t a
region = Region

layers :: [Region t a] -> Region t a
layers rs = Region (\t -> concatMap (\r -> sampleRegion r t) rs)

mapRegion :: (u -> t) -> Region t a -> Region u a
mapRegion f (Region r) = Region (r . f)

filterRegion :: (t -> a -> Bool) -> Region t a -> Region t a
filterRegion keep (Region r) = Region (\t -> filter (keep t) (r t))

-- | Apply a rigid transform to every surface in a region, preserving the keys.
moveRegion :: Floating s => (s,s,s) -> s -> Region t (Surface k s a) -> Region t (Surface k s a)
moveRegion (x,y,z) theta = fmap move
  where
    c = cos theta
    s = sin theta
    move p = p { centreX = x + c*centreX p + s*centreZ p
               , elevation = y + elevation p
               , centreZ = z + c*centreZ p - s*centreX p
               , angle = angle p + theta }
