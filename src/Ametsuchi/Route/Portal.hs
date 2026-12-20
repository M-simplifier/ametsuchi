-- | Directed crossings between two Y-up coordinate frames.
module Ametsuchi.Route.Portal
  ( Aperture (..)
  , Clearance (..)
  , Portal
  , PortalError (..)
  , portal
  , portalEntry
  , portalExit
  , portalAperture
  , reversePortal
  , fitsPortal
  , mapPortalPoint
  , mapPortalVector
  , mapPortalPose
  , Crossing (..)
  , crossPortal
  , crossPortalWithClearance
  ) where

import Ametsuchi.Types (Pose (..), V3 (..), at, rotate, unplace)
import Control.Monad (guard)

-- | The opening is centered on X, with its floor at local Y = 0.
data Aperture = Aperture
  { apertureWidth :: !Double
  , apertureHeight :: !Double
  } deriving (Eq, Show)

-- | Space required on either side of the traveller's feet and above them.
data Clearance = Clearance
  { clearanceRadius :: !Double
  , clearanceHeight :: !Double
  } deriving (Eq, Show)

data Portal = Portal !Pose !Pose !Aperture deriving (Eq, Show)

data PortalError = InvalidEntryFrame | InvalidExitFrame | InvalidAperture
  deriving (Eq, Show)

-- | Both frames point in the travel direction along their local +Z.
portal :: Pose -> Pose -> Aperture -> Either PortalError Portal
portal entry exit opening
  | not (validFrame entry) = Left InvalidEntryFrame
  | not (validFrame exit) = Left InvalidExitFrame
  | not (positive (apertureWidth opening) && positive (apertureHeight opening)) =
      Left InvalidAperture
  | otherwise = Right (Portal entry exit opening)
  where
    validFrame (Pose point angle) = finitePoint point && finite angle
    positive value = finite value && value > 0

portalEntry, portalExit :: Portal -> Pose
portalEntry (Portal entry _ _) = entry
portalExit (Portal _ exit _) = exit

portalAperture :: Portal -> Aperture
portalAperture (Portal _ _ opening) = opening

-- | Point the frames in the opposite travel direction and exchange their roles.
reversePortal :: Portal -> Portal
reversePortal (Portal entry exit opening) = Portal (turn exit) (turn entry) opening
  where
    turn (Pose point angle) = Pose point (wrapAngle (wrapAngle angle + pi))

fitsPortal :: Clearance -> Portal -> Bool
fitsPortal clearance passage =
  inside (portalAperture passage) clearance (V3 0 0 0)

mapPortalPoint :: Portal -> V3 -> V3
mapPortalPoint (Portal entry exit _) = at exit . unplace entry

-- | Use for directions, velocities and remaining displacements.
mapPortalVector :: Portal -> V3 -> V3
mapPortalVector (Portal entry exit _) = rotate (yaw exit) . rotate (negate (yaw entry))

mapPortalPose :: Portal -> Pose -> Pose
mapPortalPose passage@(Portal entry exit _) (Pose point angle) =
  Pose (mapPortalPoint passage point)
       (wrapAngle (wrapAngle angle - wrapAngle (yaw entry) + wrapAngle (yaw exit)))

wrapAngle :: Double -> Double
wrapAngle angle = atan2 (sin angle) (cos angle)

data Crossing = Crossing
  { crossingFraction :: !Double  -- ^ Fraction of the movement elapsed at the opening.
  , crossingEntry :: !V3          -- ^ Intersection point in the source space.
  , crossingExit :: !V3           -- ^ The same intersection in the destination space.
  , crossingEnd :: !V3            -- ^ End of the step in the destination space.
  } deriving (Eq, Show)

-- | Sweep a point through the entry plane. A step ending on the plane counts
-- as a crossing when it started strictly behind the plane.
crossPortal :: Portal -> V3 -> V3 -> Maybe Crossing
crossPortal = crossPortalWithClearance (Clearance 0 0)

-- | Sweep the traveller's feet. The intersection must leave the requested
-- clearance on both sides and above. Edges of the opening are inclusive.
crossPortalWithClearance :: Clearance -> Portal -> V3 -> V3 -> Maybe Crossing
crossPortalWithClearance clearance (Portal entry exit opening) start end = do
  guard (finitePoint localStart && finitePoint localEnd && startZ < 0 && endZ >= 0)
  guard (inside opening clearance localHit)
  guard (finitePoint entryHit && finitePoint exitHit && finitePoint exitEnd)
  pure Crossing
    { crossingFraction = fraction
    , crossingEntry = entryHit
    , crossingExit = exitHit
    , crossingEnd = exitEnd
    }
  where
    localStart@(V3 startX startY startZ) = unplace entry start
    localEnd@(V3 endX endY endZ) = unplace entry end
    magnitude = max (negate startZ) endZ
    before = negate startZ / magnitude
    after = endZ / magnitude
    fraction = before / (before + after)
    across a b = (1 - fraction) * a + fraction * b
    localHit = V3 (across startX endX) (across startY endY) 0
    entryHit = at entry localHit
    exitHit = at exit localHit
    exitEnd = at exit localEnd

inside :: Aperture -> Clearance -> V3 -> Bool
inside (Aperture width height) (Clearance radius headroom) (V3 x y _) =
  finite radius && radius >= 0 && finite headroom && headroom >= 0 &&
  abs x <= width / 2 - radius && y >= 0 && y <= height - headroom

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

finitePoint :: V3 -> Bool
finitePoint (V3 x y z) = all finite [x, y, z]
