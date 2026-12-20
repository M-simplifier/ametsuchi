{-# LANGUAGE BangPatterns #-}
-- | A sight probe for moving subjects over a game's own elevation field.
module GroundSight (View (..), Clearance (..), groundSight) where

import Ametsuchi.Ground (Ground, sample)
import Ametsuchi.Observe (Observation (..))
import Ametsuchi.Types (V3 (..))

-- | Both positions are in the same coordinate system as the supplied ground.
data View = View { eye :: !V3, target :: !V3 } deriving (Eq, Show)

data Clearance = Clearance
  { margin :: !Double       -- ^ Metres from ground up to the sight line.
  , fraction :: !Double     -- ^ Zero at the eye, one at the target.
  , onRay :: !V3
  } deriving (Eq, Show)

-- | Keep the earliest point with the least vertical clearance. A hole
-- contributes no measurement. Invalid input leaves the observation unknown.
groundSight :: Int -> Observation (Ground Double) View (Maybe Clearance)
groundSight steps = Observation "sight line above ground" measure
  where
    finite x = not (isNaN x || isInfinite x)
    measure field (View (V3 a b c) (V3 x y z))
      | steps <= 0 || steps > 65536 = Left "Choose 1 to 65536 intervals."
      | not (all finite [a,b,c,x,y,z]) = Left "Non-finite endpoint."
      | otherwise = go 0 Nothing
      where
        go !i !best
          | i > steps = Right best
          | not (all finite [u,v,w]) = Left "Non-finite sight line."
          | otherwise = case sample field u w of
              Nothing -> go (i+1) best
              Just h
                | not (finite (v-h)) -> Left "Non-finite ground or clearance."
                | Just prev <- best, margin prev <= v-h -> go (i+1) best
                | otherwise -> go (i+1) (Just (Clearance (v-h) t (V3 u v w)))
          where
            t = fromIntegral i / fromIntegral steps
            at p q = (1-t)*p + t*q
            u = at a x
            v = at b y
            w = at c z
