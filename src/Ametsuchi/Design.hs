-- | Place reusable plots along an authored path and assemble a source world.
module Ametsuchi.Design
  ( Station (..)
  , Spacing (..)
  , DesignError (..)
  , regularStations
  , placedId
  , placeAlong
  , assembleWorld
  ) where

import Ametsuchi.Compile (compile, source)
import Ametsuchi.Route.Path
  ( Path, PathFrame, PathOffset (..), frameDistance, frameForward, frameRight, pointAtOffset, samplePath )
import Ametsuchi.Types (Anchor (..), Form (LinkedBridge), Key, Node (..), Pose (..), Touch, V3 (..), World (..), plus, scale)
import Control.Monad (foldM, unless, when)
import Data.Foldable (traverse_)
import Data.List (intercalate)
import qualified Data.Set as Set

data Station = Station
  { stationName :: !Key
  , stationMetres :: !Double
  } deriving (Eq, Show)

data Spacing = Spacing
  { firstMetres :: !Double
  , intervalMetres :: !Double
  , stationCount :: !Int
  } deriving (Eq, Show)

data DesignError
  = InvalidSpacing
  | EmptyLayoutName
  | EmptyStationName
  | DuplicateStation !Key
  | InvalidStationDistance !Key
  | StationOutsidePath !Key
  | EmptyTemplateId
  | DuplicateTemplateNode !Key
  | MissingTemplateParent !Key !Key
  | InvalidPlacementPose !Key
  deriving (Eq, Show)

-- | Fixed-interval stations named @0@, @1@ and so on. Increasing the count
-- leaves the existing station names and distances intact.
regularStations :: Spacing -> Either DesignError [Station]
regularStations (Spacing first gap count)
  | count < 0 || not (finite first && first >= 0 && finite gap && gap > 0) = Left InvalidSpacing
  | not (all finite distances && and (zipWith (<) distances (drop 1 distances))) = Left InvalidSpacing
  | otherwise = Right (zipWith Station (map show indices) distances)
  where
    indices = [0 .. count - 1]
    distances = [first + fromIntegral index * gap | index <- indices]

-- | Compute the node ID used by 'placeAlong'. Colons and percent signs in
-- each name are escaped so distinct name triples stay distinct.
placedId :: Key -> Key -> Key -> Key
placedId layout station original = intercalate ":" (map (concatMap escape) [layout, station, original])
  where
    escape ':' = "%3A"
    escape '%' = "%25"
    escape char = [char]

-- | Repeat a plot at the given stations. A root node's local X, Y and Z are
-- right, up and forward offsets in the sampled frame. Root yaw adds to the
-- path heading. Child poses stay local to their parents within the copy.
placeAlong :: Key -> Path -> [Station] -> [Node] -> Either DesignError [Node]
placeAlong layout path stations template = do
  when (null layout) (Left EmptyLayoutName)
  _ <- uniqueNames EmptyStationName DuplicateStation (map stationName stations)
  names <- uniqueNames EmptyTemplateId DuplicateTemplateNode (map nodeId template)
  traverse_ (checkParent names) template
  concat <$> traverse stamp stations
  where
    checkParent names node = do
      traverse_ check (parent node)
      case form node of
        LinkedBridge (Anchor a _) (Anchor b _) _ -> check a >> check b
        _ -> Right ()
      where
        check target = unless (Set.member (takeWhile (/= '/') target) names)
          (Left (MissingTemplateParent (nodeId node) target))

    stamp (Station name distance) = do
      unless (finite distance) (Left (InvalidStationDistance name))
      frame <- maybe (Left (InvalidStationDistance name)) Right (samplePath path distance)
      unless (frameDistance frame == distance) (Left (StationOutsidePath name))
      traverse (copy frame name) template

    copy frame station node = do
      let key = placedId layout station (nodeId node)
          anchor (Anchor name offset) = Anchor (copyParent station name) offset
          (located,recipe) = case form node of
            LinkedBridge a b w -> (local node, LinkedBridge (anchor a) (anchor b) w)
            other -> case parent node of
              Nothing -> (inFrame frame (local node), other)
              Just _ -> (local node, other)
      unless (finitePose located) (Left (InvalidPlacementPose key))
      pure node { nodeId = key, parent = fmap (copyParent station) (parent node)
                , local = located, form = recipe }

    copyParent station target =
      let (ownerId, partSuffix) = break (== '/') target
      in placedId layout station ownerId ++ partSuffix

uniqueNames :: DesignError -> (Key -> DesignError) -> [Key] -> Either DesignError (Set.Set Key)
uniqueNames empty duplicate = foldM insert Set.empty
  where
    insert known key
      | null key = Left empty
      | Set.member key known = Left (duplicate key)
      | otherwise = Right (Set.insert key known)

inFrame :: PathFrame -> Pose -> Pose
inFrame frame (Pose (V3 side height forward) turn) =
  Pose (pointAtOffset frame (PathOffset side height) `plus` scale forward (frameForward frame))
       (wrapAngle (heading + wrapAngle turn))
  where
    V3 forwardX _ forwardZ = frameForward frame
    V3 rightX _ rightZ = frameRight frame
    heading
      | forwardX == 0 && forwardZ == 0 = atan2 (negate rightZ) rightX
      | otherwise = atan2 forwardX forwardZ
    wrapAngle angle = atan2 (sin angle) (cos angle)

finitePose :: Pose -> Bool
finitePose (Pose (V3 x y z) angle) = all finite [x, y, z, angle]

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

-- | Combine independent node lists and author-supplied retouches. Use the
-- normal scene compiler to validate the assembled world before returning it.
assembleWorld :: Int -> [[Node]] -> [Touch] -> Either [String] World
assembleWorld worldSeed layers retouches = source <$> compile (World worldSeed (concat layers) retouches)
