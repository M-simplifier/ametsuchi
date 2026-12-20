-- | Search a directed network of authored places and links. A link's payload
-- can carry its geometry, mode, clearance or anything the game needs to travel it.
module Ametsuchi.Route.Graph
  ( Place (..)
  , Link (..)
  , RouteGraph
  , GraphError (..)
  , routeGraph
  , findPlace
  , findLink
  , linksFrom
  , Route (..)
  , RouteError (..)
  , shortestRoute
  ) where

import Ametsuchi.Types (Key, Pose (..), V3 (..))
import Control.Monad (foldM, unless)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)

-- | The pose is expressed in the coordinate space named by 'placeSpace'.
data Place = Place
  { placeId :: !Key
  , placeSpace :: !Key
  , placePose :: !Pose
  } deriving (Eq, Show)

data Link a = Link
  { linkId :: !Key
  , linkFrom :: !Key
  , linkTo :: !Key
  , linkPayload :: !a
  } deriving (Eq, Show, Functor)

data RouteGraph a = RouteGraph !(Map Key Place) !(Map Key (Link a)) !(Map Key [Link a])
  deriving (Eq, Show)

data GraphError
  = EmptyPlaceId
  | EmptySpaceId !Key
  | InvalidPlacePose !Key
  | DuplicatePlace !Key
  | EmptyLinkId
  | DuplicateLink !Key
  | UnknownLinkEnd !Key !Key  -- ^ Link and missing place.
  deriving (Eq, Show)

routeGraph :: [Place] -> [Link a] -> Either GraphError (RouteGraph a)
routeGraph places links = do
  placeMap <- foldM addPlace Map.empty places
  linkMap <- foldM (addLink placeMap) Map.empty links
  pure (RouteGraph placeMap linkMap (bySource linkFrom (Map.elems linkMap)))
  where
    addPlace index place
      | null name = Left EmptyPlaceId
      | null (placeSpace place) = Left (EmptySpaceId name)
      | not (finitePose (placePose place)) = Left (InvalidPlacePose name)
      | Map.member name index = Left (DuplicatePlace name)
      | otherwise = Right (Map.insert name place index)
      where name = placeId place
    addLink placesIndex index link
      | null name = Left EmptyLinkId
      | Map.member name index = Left (DuplicateLink name)
      | otherwise = do
          checkEnd (linkFrom link)
          checkEnd (linkTo link)
          pure (Map.insert name link index)
      where
        name = linkId link
        checkEnd end = unless (Map.member end placesIndex) (Left (UnknownLinkEnd name end))

bySource :: (a -> Key) -> [a] -> Map Key [a]
bySource source = foldr insert Map.empty
  where insert link = Map.insertWith (++) (source link) [link]

findPlace :: Key -> RouteGraph a -> Maybe Place
findPlace key (RouteGraph places _ _) = Map.lookup key places

findLink :: Key -> RouteGraph a -> Maybe (Link a)
findLink key (RouteGraph _ links _) = Map.lookup key links

-- | Outgoing links in ascending order of link ID.
linksFrom :: Key -> RouteGraph a -> [Link a]
linksFrom key (RouteGraph _ _ links) = Map.findWithDefault [] key links

data Route a = Route
  { routeStart :: !Key
  , routeLinks :: ![Link a]
  , routeCost :: !Double
  } deriving (Eq, Show)

data RouteError
  = UnknownPlace !Key
  | InvalidLinkCost !Key
  | RouteCostOverflow !Key !Key  -- ^ Start and goal.
  deriving (Eq, Show)

-- | Find the cheapest route under a snapshot of the game's traversal rules.
-- A cost of 'Nothing' excludes a link. Each included cost must be finite
-- and nonnegative. Equal-cost alternatives leave the first discovery in place.
-- Outgoing links are visited by link ID, and frontier ties by place ID.
shortestRoute :: (Link a -> Maybe Double) -> RouteGraph a -> Key -> Key
              -> Either RouteError (Maybe (Route a))
shortestRoute costFor (RouteGraph places links _) start goal = do
  checkPlace start
  checkPlace goal
  choices <- traverse checkCost (Map.elems links)
  let outgoing = bySource (linkFrom . snd) (catMaybes choices)
  case search outgoing of
    Nothing -> Right Nothing
    Just (cost, reversedLinks)
      | isInfinite cost -> Left (RouteCostOverflow start goal)
      | otherwise -> Right (Just (Route start (reverse reversedLinks) cost))
  where
    checkPlace key = unless (Map.member key places) (Left (UnknownPlace key))
    checkCost link = case costFor link of
      Nothing -> Right Nothing
      Just cost
        | finite cost && cost >= 0 -> Right (Just (cost, link))
        | otherwise -> Left (InvalidLinkCost (linkId link))
    search outgoing = visit (Map.singleton (0, start) []) (Map.singleton start 0)
      where
        visit pending best = case Map.minViewWithKey pending of
          Nothing -> Nothing
          Just (((cost, here), itinerary), rest)
            | Just cost /= Map.lookup here best -> visit rest best
            | here == goal -> Just (cost, itinerary)
            | otherwise ->
                let choices = Map.findWithDefault [] here outgoing
                    (pending', best') = List.foldl' (extend cost itinerary) (rest, best) choices
                in visit pending' best'
        extend cost itinerary state@(pending, best) (weight, link)
          | maybe True (candidate <) (Map.lookup next best) =
              (Map.insert (candidate, next) (link : itinerary) pending, Map.insert next candidate best)
          | otherwise = state
          where
            candidate = cost + weight
            next = linkTo link

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

finitePose :: Pose -> Bool
finitePose (Pose (V3 x y z) angle) = all finite [x, y, z, angle]
