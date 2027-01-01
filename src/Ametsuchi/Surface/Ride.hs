-- | Contact with a moving height field. Share the same height function with
-- geometry and effects. Query one continuous sheet at a time, in metres and
-- seconds, with both foot positions expressed in the same coordinate frame.
module Ametsuchi.Surface.Ride
  ( Step, step, stepMaybe, startHeight, endHeight, startGap, endGap, rise
  , lands, tangentRise
  ) where

type Point s = (s,s,s)

-- | Heights and signed foot clearances (positive above the sheet), and
-- the mean vertical speed of the surface along this horizontal step.
data Step s = Step !s !s !s !s !s deriving (Eq, Show)

startHeight, endHeight, startGap, endGap, rise :: Step s -> s
startHeight (Step h _ _ _ _) = h
endHeight   (Step _ h _ _ _) = h
startGap    (Step _ _ g _ _) = g
endGap      (Step _ _ _ g _) = g
rise        (Step _ _ _ _ v) = v

-- | Sample @height t x z@ at the previous and proposed feet. The height
-- difference includes both the wave's motion and travel up or down a slope.
-- It does not include the traveller's own vertical motion.
step :: RealFloat s => (s -> s -> s -> s) -> s -> s -> Point s -> Point s -> Maybe (Step s)
step h = stepMaybe (\t x z -> Just (h t x z))

-- | For a bounded sheet or a solver that can fail. No contact is inferred
-- from an absent endpoint, a non-increasing clock or non-finite arithmetic.
stepMaybe :: RealFloat s => (s -> s -> s -> Maybe s) -> s -> s
          -> Point s -> Point s -> Maybe (Step s)
stepMaybe h t u (x,y,z) (a,b,c)
  | dt > 0 && all finite [dt,t,u,x,y,z,a,b,c] = do
      lo <- h t x z
      hi <- h u a c
      let g = y-lo
          j = b-hi
          v = (hi-lo)/dt
      if all finite [lo,hi,g,j,v] then Just (Step lo hi g j v) else Nothing
  | otherwise = Nothing
  where dt = u-t

-- | One-way acquisition with allowances for initial penetration and final
-- separation, both nonnegative. A separating foot cannot acquire support.
-- Existing riders, jumps and footprint ownership are caller decisions.
-- Endpoint test only. Subdivide for crests that can pass between samples.
lands :: RealFloat s => s -> s -> Step s -> Bool
lands penetration separation s =
  penetration >= 0 && separation >= 0 && finite penetration && finite separation &&
  startGap s >= negate penetration && endGap s <= separation && endGap s <= startGap s

-- | Instantaneous vertical speed for a foot moving at world horizontal
-- velocity @(vx,vz)@. The second argument is the sampled height, upward
-- normal and material velocity. Solve @n dot (v - materialVelocity) = 0@.
-- Works with horizontal drift too. Vertical or overturned sheets fail.
tangentRise :: RealFloat s => (s,s) -> (s,Point s,Point s) -> Maybe s
tangentRise (vx,vz) (h,(nx,ny,nz),(ux,uy,uz))
  | ny > 0 && all finite [h,nx,ny,nz,ux,uy,uz,vx,vz,v] = Just v
  | otherwise = Nothing
  where v = uy - (nx*(vx-ux) + nz*(vz-uz))/ny

finite :: RealFloat s => s -> Bool
finite x = not (isNaN x || isInfinite x)
