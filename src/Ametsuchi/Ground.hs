-- | Algebra of partial elevation fields. A missing sample is a hole, not zero.
-- Distances are in metres. Choose Float or Double once for a whole composition.
module Ametsuchi.Ground
  ( Ground, ground, sample, plane, highest, first, cut, clip
  , liftGround, reframe, graded, feather, mound, oval
  , Knot(..), Profile, profile, section, ribbon, outline
  ) where

import Control.Applicative ((<|>))
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map

newtype Ground s = Ground { sample :: s -> s -> Maybe s }

ground :: (s -> s -> Maybe s) -> Ground s
ground = Ground

plane :: s -> Ground s
plane h = Ground (\_ _ -> Just h)

highest :: Ord s => Ground s -> Ground s -> Ground s
highest a b = Ground (\x z -> max (sample a x z) (sample b x z))

-- | Source order is significant. A bridge masks an underwater terrain.
first :: Ground s -> Ground s -> Ground s
first a b = Ground (\x z -> sample a x z <|> sample b x z)

cut, clip :: (s -> s -> Bool) -> Ground s -> Ground s
cut f = clip (\x z -> not (f x z))
clip f g = Ground (\x z -> if f x z then sample g x z else Nothing)

liftGround :: (s -> s -> s -> s) -> Ground s -> Ground s
liftGround f g = Ground (\x z -> fmap (f x z) (sample g x z))

-- | Contravariant in horizontal coordinates. The mapping is world to local.
reframe :: (s -> s -> (s,s)) -> Ground s -> Ground s
reframe f g = Ground (\x z -> uncurry (sample g) (f x z))

-- | Cubic smoothstep, with reversed edges supported. A zero-width transition
-- is right-continuous.
feather :: (Ord s, Fractional s) => s -> s -> s -> s
feather a b x
  | a == b = if x < a then 0 else 1
  | otherwise = t*t*(3 - 2*t)
  where t = max 0 (min 1 ((x-a)/(b-a)))

-- | Blend towards a target grade without creating a floor across a void.
graded :: (Ord s, Fractional s) => (s -> s -> s) -> (s -> s -> s) -> Ground s -> Ground s
graded weight grade = liftGround (\x z h -> h + max 0 (min 1 (weight x z)) * (grade x z - h))

oval :: (Ord s, Fractional s) => (s,s) -> (s,s) -> s -> s -> Bool
oval (cx,cz) (rx,rz) x z = rx > 0 && rz > 0 && a*a+b*b <= 1
  where a = (x-cx)/rx
        b = (z-cz)/rz

-- | Compact displacement with a horizontal tangent at its boundary.
mound :: (Ord s, Fractional s) => (s,s) -> (s,s) -> s -> s -> s -> s
mound (cx,cz) (rx,rz) h x z
  | rx <= 0 || rz <= 0 = 0
  | otherwise = h*q*q
  where a = (x-cx)/rx
        b = (z-cz)/rz
        q = max 0 (1-(a*a+b*b))

-- | Longitudinal station, centreline, grade and half-width.
data Knot s = Knot { station :: !s, across :: !s, level :: !s, radius :: !s }
  deriving (Eq, Show)

data Profile s = Profile !(Map.Map s (Knot s)) !(Knot s) !(Knot s)
  deriving (Eq, Show)

profile :: RealFloat s => NonEmpty (Knot s) -> Either String (Profile s)
profile ks@(_ :| rest)
  | null rest = Left "A profile needs at least two stations"
  | any invalid ks = Left "Profile values must be finite and radii positive"
  | not (and (zipWith (<) positions (drop 1 positions))) = Left "Stations must increase"
  | otherwise = Right (Profile (Map.fromDistinctAscList (zip positions rows)) (NE.head ks) (NE.last ks))
  where rows = NE.toList ks
        positions = map station rows
        invalid (Knot s x y r) = r <= 0 || any (\n -> isNaN n || isInfinite n) [s,x,y,r]

-- | Clamp at endpoints. The caller owns the easing curve in each span.
section :: (Fractional s, Ord s) => (s -> s) -> Profile s -> s -> Knot s
section ease (Profile ks lo hi) z
  | z <= station lo = lo
  | z >= station hi = hi
  | otherwise = case (Map.lookupLE z ks,Map.lookupGT z ks) of
      (Just (_,a), Just (_,b)) ->
        let t = ease ((z-station a)/(station b-station a))
            mix f = f a+(f b-f a)*t
        in Knot z (mix across) (mix level) (mix radius)
      _ -> lo

ribbon :: (Ord s, Fractional s) => (s -> s) -> Profile s -> Ground s
ribbon ease p@(Profile _ lo hi) = Ground $ \x z ->
  let k = section ease p z
      ((left,_,_),(right,_,_)) = outline k
  in if z >= station lo && z <= station hi && left <= x && x <= right
     then Just (level k) else Nothing

-- | Corresponding left and right edge points, suitable for a strip mesh.
outline :: Num s => Knot s -> ((s,s,s),(s,s,s))
outline (Knot z x y r) = ((x-r,y,z),(x+r,y,z))
