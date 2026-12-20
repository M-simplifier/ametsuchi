-- | Marks belong to a support, even after the foot leaves. A 'Trail' is
-- a sparse field of wear in that support's own metre coordinates. Retain
-- the individual 'Step' values separately if the story needs a history.
module Ametsuchi.Trail
  ( Contact, contact, localContact, contactKey, localXZ, reproject, carry
  , Step(..), Trail, TrailError(..), newTrail, record, recordMany
  , wearAt, patches, prune, cellCount
  ) where

import Ametsuchi.Surface (Surface(..), Motion(..), follow, supports, toLocal, toWorld)
import Control.Monad (foldM, guard)
import qualified Data.Map.Strict as M

-- | The material point (u,0,w) on a named support. Use stable keys across
-- poses and fresh keys for replacements. Distances do not scale on resize.
data Contact k s = Contact !k !s !s deriving (Eq, Ord, Show)

contactKey :: Contact k s -> k
contactKey (Contact k _ _) = k

localXZ :: Contact k s -> (s,s)
localXZ (Contact _ u w) = (u,w)

-- | For an already established support, e.g. a terrain chart or a save.
-- The caller owns the chart boundary and its mapping back to the terrain.
localContact :: RealFloat s => k -> (s,s) -> Maybe (Contact k s)
localContact k (u,w) = Contact k u w <$ guard (finite u && finite w)

-- | Check the footprint and vertical distance to the top (metres).
-- Capture at the pose at the instant of contact, never at render time.
contact :: RealFloat s => s -> Surface k s a -> (s,s,s) -> Maybe (Contact k s)
contact tolerance p xyz@(x,y,z) = do
  guard (finite tolerance && tolerance >= 0 && valid p)
  guard (abs (y - elevation p) <= tolerance && supports 0 x z p)
  let (u,_,w) = toLocal p xyz
  localContact (surfaceKey p) (u,w)

-- | A different key, a shrunken top or an invalid pose cannot carry a mark.
reproject :: (Eq k, RealFloat s) => Surface k s a -> Contact k s -> Maybe (s,s,s)
reproject p (Contact k u w) = do
  guard (surfaceKey p == k && valid p)
  let frame = p {centreX = 0, centreZ = 0, angle = 0}
  guard (supports 0 u w frame)
  let point@(x,_,z) = toWorld p (u,0,w)
  point <$ guard (finite x && finite z)

-- | Position and velocity for a planted foot. After liftoff use
-- 'reproject' for the mark and the game's free motion for the body.
carry :: (Eq k, RealFloat s) => s -> Surface k s a -> Surface k s b
      -> Contact k s -> Maybe (Motion s)
carry dt a b c@(Contact _ u w) = do
  _ <- reproject a c
  _ <- reproject b c
  motion@(Motion _ (vx,vy,vz)) <- follow dt a b (u,0,w)
  motion <$ guard (all finite [vx,vy,vz])

valid :: RealFloat s => Surface k s a -> Bool
valid p = halfWidth p > 0 && halfDepth p > 0 &&
  all finite [centreX p, elevation p, centreZ p, halfWidth p, halfDepth p, angle p]

finite :: RealFloat s => s -> Bool
finite x = not (isNaN x || isInfinite x)

-- | One accepted footfall. The actor can be any provenance, including ().
-- Deposit once per event, not once per rendered frame. Time is an absolute
-- clock in seconds or another nondecreasing measure of exposure.
data Step actor k s = Step
  { walker :: actor, steppedAt :: !s, footprintAt :: !(Contact k s), pressure :: !s }
  deriving (Eq, Show)

data TrailError = InvalidCellSize | InvalidRecovery | InvalidTime
                | TimeReversed | InvalidPressure | CellOutOfRange
  deriving (Eq, Ord, Show)

-- The last real point, time and strength. Keep the timestamp of the
-- deposit so that observing/pruning at intermediate times introduces no drift.
data Patch k s = Patch !(Contact k s) !s !s deriving (Eq, Show)
type Cell k = (k,Integer,Integer)
data Trail k s = Trail !s !s !(Maybe s) !(M.Map (Cell k) (Patch k s))
  deriving (Eq, Show)

-- | Cell side in metres, then linear recovery per clock unit. Zero recovery
-- preserves tracks. A full cell has strength 1.
newTrail :: RealFloat s => s -> s -> Either TrailError (Trail k s)
newTrail size rate
  | not (finite size && size > 0) = Left InvalidCellSize
  | not (finite rate && rate >= 0) = Left InvalidRecovery
  | otherwise = Right (Trail size rate Nothing M.empty)

-- Cells are centred on integer multiples of the side, lower edge included.
cell :: RealFloat s => s -> Contact k s -> Either TrailError (Cell k)
cell size (Contact k u w) = (k,,) <$> index u <*> index w
 where
  index x
    | finite q = Right (floor (q + 0.5))
    | otherwise = Left CellOutOfRange
   where q = x / size

checkTime :: RealFloat s => s -> Maybe s -> Either TrailError ()
checkTime t lastTime
  | not (finite t) = Left InvalidTime
  | maybe False (> t) lastTime = Left TimeReversed
  | otherwise = Right ()

remaining :: RealFloat s => s -> s -> Patch k s -> s
remaining rate t (Patch _ since strength)
  | rate == 0 = strength
  | otherwise = max 0 (strength - loss)
 where
  elapsed = t - since
  loss | isInfinite elapsed = rate*t - rate*since
       | otherwise = rate*elapsed

-- | O(log n). Only the touched cell is aged. The application resolves
-- duplicate deliveries before recording. Equal timestamps are allowed.
record :: (Ord k, RealFloat s) => Step actor k s -> Trail k s -> Either TrailError (Trail k s)
record (Step _ t c amount) (Trail size rate clock cells) = do
  checkTime t clock
  if finite amount && amount > 0 then pure () else Left InvalidPressure
  key <- cell size c
  let deposit old = Just (Patch c t (min 1 (amount + maybe 0 (remaining rate t) old)))
  pure $! Trail size rate (Just t) (M.alter deposit key cells)

-- | Submit in time order. A rejected batch leaves the caller's snapshot intact.
recordMany :: (Foldable f, Ord k, RealFloat s)
           => f (Step actor k s) -> Trail k s -> Either TrailError (Trail k s)
recordMany steps start = foldM (flip record) start steps

-- | O(log n). Read without advancing the clock or materialising the field.
wearAt :: (Ord k, RealFloat s) => s -> Contact k s -> Trail k s -> Either TrailError s
wearAt t c (Trail size rate clock cells) = do
  checkTime t clock
  key <- cell size c
  pure (maybe 0 (remaining rate t) (M.lookup key cells))

-- | Live cells in key and grid order, each represented by its most recent
-- contact, not a grid centre that might lie off the edge of the surface.
patches :: RealFloat s => s -> Trail k s -> Either TrailError [(Contact k s,s)]
patches t (Trail _ rate clock cells) = do
  checkTime t clock
  pure [(c,v) | p@(Patch c _ _) <- M.elems cells, let v = remaining rate t p, v > 0]

-- | Explicit O(n) housekeeping, e.g. on leaving a district. Sets the
-- earliest admissible time to t. Live deposits keep their original dates.
prune :: RealFloat s => s -> Trail k s -> Either TrailError (Trail k s)
prune t (Trail size rate clock cells) = do
  checkTime t clock
  pure $! Trail size rate (Just t) (M.filter ((> 0) . remaining rate t) cells)

-- | Includes expired cells until the next 'prune'.
cellCount :: Trail k s -> Int
cellCount (Trail _ _ _ cells) = M.size cells
