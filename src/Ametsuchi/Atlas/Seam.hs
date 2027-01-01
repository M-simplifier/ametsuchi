-- | Two views of neighbouring districts. Use a 'Seam' to express a whole
-- step in one local frame, and a 'Layout' for distances along the itinerary.
-- The axes and unit of length agree on both sides. Velocities, directions
-- and coordinates local to a support are already in the right frame.
module Ametsuchi.Atlas.Seam
  ( Seam, pair, pairAt, source, target, inverse, station, point, surface, arrival
  , Layout, layout, project, unproject
  ) where

import qualified Ametsuchi.Atlas as A
import qualified Ametsuchi.Surface as S
import Control.Monad (guard)
import Data.List.NonEmpty (NonEmpty)
import Data.Traversable (mapAccumL)

type Point s = (s,s,s)
data Direction = Forward | Backward deriving (Eq, Show)

-- | A directed translation. Only adjacent stops in travel order can meet.
data Seam k s = Seam !Direction !k !k !(Point s) !(Point s)
  deriving (Eq, Show)

source, target :: Seam k s -> k
source (Seam _ a _ _ _) = a
target (Seam _ _ b _ _) = b

-- | Join the exit of the first band to the entrance of its successor.
pair :: (Ord k, RealFloat s) => A.Atlas k s a -> k -> k -> Maybe (Seam k s)
pair atlas a b = do
  f <- A.address atlas a
  t <- A.address atlas b
  pairAt atlas a b (0,0,A.end f) (0,0,A.start t)

-- | Join two surveyed marks (X, Y up, station). Local marks may be on
-- auxiliary sheets outside the indexed bands. The caller owns those sheets.
pairAt :: (Ord k, RealFloat s) => A.Atlas k s a -> k -> k
       -> Point s -> Point s -> Maybe (Seam k s)
pairAt atlas a b p@(x,y,z) q@(u,v,w) = do
  guard (A.after atlas a == Just b && all finite [x,y,z,u,v,w])
  pure (Seam Forward a b p q)

inverse :: Seam k s -> Seam k s
inverse (Seam d a b p q) = Seam (case d of Forward -> Backward; Backward -> Forward) b a q p

-- Subtract a nearby origin first. Leave unchanged axes bit-for-bit intact.
shift :: (Eq s, Num s) => s -> s -> s -> s
shift a b x | a == b = x
            | otherwise = b + (x-a)

-- | Raw translation on either side of the cut, including a trailing camera.
station :: (Eq s, Num s) => Seam k s -> s -> s
station (Seam _ _ _ (_,_,a) (_,_,b)) = shift a b

point :: (Eq s, Num s) => Seam k s -> Point s -> Point s
point (Seam _ _ _ (x,y,z) (u,v,w)) (i,j,k) = (shift x u i, shift y v j, shift z w k)

-- | Transform the centre. The key, material, rotation and footprint survive.
-- Put both samples in one frame before calling 'S.follow'.
surface :: (Eq s, Num s) => Seam k s -> S.Surface i s a -> S.Surface i s a
surface seam deck = deck { S.centreX = u, S.elevation = v, S.centreZ = w }
  where (u,v,w) = point seam (S.centreX deck,S.elevation deck,S.centreZ deck)

-- | The proposed station, expressed in the destination frame if it crossed
-- this cut. The forward side owns equality. A backward step can round up
-- to the excluded end, so move it to the closest representable value below.
-- Handles one cut. Check the far extent or continue across subsequent cuts.
arrival :: RealFloat s => Seam k s -> s -> Maybe s
arrival seam@(Seam d _ _ (_,_,a) (_,_,b)) s = do
  guard (finite s && case d of Forward -> s >= a; Backward -> s < a)
  let z = station seam s
      result = case d of
        Backward | z >= b -> below b
        _ -> z
  guard (finite result)
  pure result

finite :: RealFloat s => s -> Bool
finite x = not (isNaN x || isInfinite x)

-- At a positive radix power the spacing below is smaller than above.
-- Clamp the quantum at the subnormal floor, also for zero.
below :: RealFloat s => s -> s
below x = x - encodeFloat 1 step
  where
    (m,e) = decodeFloat x
    digits = floatDigits x
    least = fst (floatRange x) - digits
    step | x == 0 = least
         | m == floatRadix x ^ (digits-1) = max least (e-1)
         | otherwise = max least e

-- | A second index with no gaps, starting at zero. The original atlas and
-- its station addresses remain untouched.
newtype Layout k s = Layout (A.Atlas k s (s,s)) deriving (Eq, Show)

-- | Give each stop its continuous local entry and exit, in travel order.
-- May use a wider scalar than the source atlas. Reject non-finite, reversed
-- or numerically collapsed spans through the usual atlas checks.
layout :: (Ord k, RealFloat s) => A.Atlas k q a -> (k -> (s,s))
       -> Either (NonEmpty (A.AtlasIssue k)) (Layout k s)
layout atlas extent = Layout <$> A.atlas spans order
  where
    order = A.travel atlas
    (_,spans) = mapAccumL place 0 order
    place offset key = (limit,A.Band key offset limit (lo,hi))
      where
        (lo,hi) = extent key
        limit = offset + (hi-lo)

-- | Local coordinate to map distance. Both endpoints are drawable, so an
-- exit and the following entrance project to exactly the same mark.
project :: (Ord k, RealFloat s) => Layout k s -> k -> s -> Maybe s
project (Layout atlas) k x = do
  band <- A.address atlas k
  let (a,b) = A.contents band
  guard (a <= x && x <= b)
  pure (if x == b then A.end band else interior a (A.start band) (A.end band) x)

-- | Map distance to a stop and local coordinate. Half-open ownership, just
-- like 'A.locate'. The route's final exit is outside the itinerary.
unproject :: (Ord k, RealFloat s) => Layout k s -> s -> Maybe (k,s)
unproject (Layout atlas) x = do
  band <- A.locate atlas x
  let (a,b) = A.contents band
  pure (A.district band,interior (A.start band) a b x)

interior :: RealFloat s => s -> s -> s -> s -> s
interior from lo hi x
  | y >= hi = below hi
  | otherwise = y
  where y = shift from lo x
