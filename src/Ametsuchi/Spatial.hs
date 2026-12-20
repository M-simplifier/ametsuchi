-- | An immutable index over closed, axis-aligned boxes. Payloads can be
-- entity IDs, scene parts, collision shapes, or any other application data.
-- Enumeration queries preserve tree order for a given index. The order
-- can change when the index is rebuilt.
module Ametsuchi.Spatial
  ( Index
  , build
  , buildBy
  , refit
  , indexBounds
  , overlaps
  , query
  , queryInOrder
  , queryXZ
  , along
  , within
  , nearest
  , Plane (..)
  , queryFrustum
  , SegmentInterval (..)
  , Hit (..)
  , raycast
  ) where

import Ametsuchi.Types (Bounds (..), V3 (..), scale)
import Data.Foldable qualified as Foldable
import Data.List (sortOn)
import Data.Maybe (isJust, mapMaybe)

-- | A snapshot of bounded objects. Mapping over an index transforms its
-- payloads without moving their boxes. Use 'refit' when the boxes move.
newtype Index a = Index (Maybe (Tree a))
  deriving (Functor)

data Tree a
  = Leaf !Bounds ![Entry a]
  | Branch !Bounds !(Tree a) !(Tree a)
  deriving (Functor)

-- The ordinal supplies a stable tie-break for nearest and raycast.
data Entry a = Entry !Bounds !Int a
  deriving (Functor)

-- | Build from a finite list of entries. The corners are ordered per axis.
-- Entries with non-finite coordinates are omitted. Duplicate entries and
-- boxes of zero extent are retained.
build :: [(Bounds, a)] -> Index a
build pairs = Index (pack (length entries) entries)
  where
    entries = mapMaybe (uncurry checkedEntry) (zip [0..] pairs)

-- | Build an index using a bounding box function for the payload type.
buildBy :: (a -> Bounds) -> [a] -> Index a
buildBy boxOf = build . map (\value -> (boxOf value, value))

-- | Change payloads and boxes in linear time while retaining the existing
-- partition. Drop entries whose new boxes are non-finite. A fresh 'build'
-- can restore spatial locality after large movements.
refit :: (a -> (Bounds, b)) -> Index a -> Index b
refit update (Index root) = Index (root >>= refresh)
  where
    refresh (Leaf _ entries) = makeLeaf (mapMaybe move entries)
    refresh (Branch _ left right) = makeBranch (refresh left) (refresh right)
    move (Entry _ ordinal value) = checkedEntry ordinal (update value)

-- | The union of all indexed boxes, if the index contains an entry.
indexBounds :: Index a -> Maybe Bounds
indexBounds (Index tree) = treeBounds <$> tree

-- | Test whether two closed boxes overlap, including contact at their
-- faces, edges, or corners. A non-finite box has no overlap.
overlaps :: Bounds -> Bounds -> Bool
overlaps a b = case (ordered a, ordered b) of
  (Just first, Just second) -> touches first second
  _ -> False

-- | Find entries whose boxes overlap the given closed box.
query :: Bounds -> Index a -> [a]
query box index = case ordered box of
  Just region -> collect (touches region) index
  Nothing -> []

-- | The same matches as 'query', in original insertion order. This sorts
-- only the matches. Use it when coincident contacts have authored priority.
queryInOrder :: Bounds -> Index a -> [a]
queryInOrder box index = case ordered box of
  Just region -> map snd (sortOn fst (collectWith (,) (touches region) index))
  Nothing -> []

-- | Find entries whose boxes cover a horizontal point, at any height.
queryXZ :: Double -> Double -> Index a -> [a]
queryXZ x z index
  | finite x && finite z = collect contains index
  | otherwise = []
  where
    contains (Bounds (V3 minX _ minZ) (V3 maxX _ maxZ)) =
      minX <= x && x <= maxX && minZ <= z && z <= maxZ

-- | Find entries whose boxes meet the closed segment from start to end.
-- The segment can have zero length. The results are broadphase candidates
-- for the shapes or other entities behind each indexed box.
along :: V3 -> V3 -> Index a -> [a]
along start end index
  | finitePoint start && finitePoint end = collect (isJust . clipSegment start end) index
  | otherwise = []

-- | Find boxes at most the given Euclidean distance in metres from a point.
-- A point inside a box has distance zero. The radius must be finite and
-- nonnegative.
within :: V3 -> Double -> Index a -> [a]
within point radius index
  | finitePoint point && finite radius && radius >= 0 =
      collect ((<= Metres radius) . distanceTo point) index
  | otherwise = []

-- | Find the payload whose box is closest to the point. Equal distances
-- select the first entry supplied to 'build' or 'buildBy'.
nearest :: V3 -> Index a -> Maybe a
nearest point index
  | finitePoint point = valueOf <$> bestCandidate measure id score index
  | otherwise = Nothing
  where
    measure = Just . distanceTo point
    score distance value = Just (distance, value)
    valueOf (Rated _ _ value) = value

-- | An inward-facing plane. Its closed half-space satisfies
-- @dot planeNormal point + planeOffset >= 0@. The normal can have any
-- finite, nonzero length.
data Plane = Plane
  { planeNormal :: !V3
  , planeOffset :: !Double
  }
  deriving (Eq, Show)

-- | Conservatively cull boxes against the supplied inward-facing planes.
-- A box survives when some point in it passes each plane's test. Use any
-- number of planes. An empty list accepts the entire index and an invalid
-- plane yields no candidates.
queryFrustum :: [Plane] -> Index a -> [a]
queryFrustum planes index
  | all validPlane planes = collect (\box -> all (`facesBox` box) planes) index
  | otherwise = []

-- | Closed interval in the segment parameter, with zero at the start and
-- one at the end. A segment wholly inside a box has the interval [0, 1].
data SegmentInterval = SegmentInterval
  { entryTime :: !Double
  , exitTime :: !Double
  }
  deriving (Eq, Show)

-- | The parameter of an intersection and the caller's hit data.
data Hit a = Hit
  { hitTime :: !Double
  , hitValue :: a
  }
  deriving (Eq, Show, Functor)

-- | Find the earliest accepted hit on a closed segment. The callback sees
-- only entries whose boxes intersect the segment. Return the earliest hit
-- of the enclosed shape, or 'Nothing' to reject the candidate. A hit must
-- have a finite segment parameter within the supplied interval, with a
-- small allowance for rounding. Equal times select the first entry
-- supplied to 'build' or 'buildBy'. The callback may be skipped when its
-- box starts beyond an accepted hit.
raycast :: V3 -> V3 -> (SegmentInterval -> a -> Maybe (Hit b)) -> Index a -> Maybe (Hit b)
raycast start end intersect index
  | finitePoint start && finitePoint end =
      toHit <$> bestCandidate (clipSegment start end) earliest score index
  | otherwise = Nothing
  where
    earliest interval = max 0 (entryTime interval - parameterRoundoff)
    score interval value = do
      Hit t payload <- intersect interval value
      if earliest interval <= t && t <= min 1 (exitTime interval + parameterRoundoff)
        then Just (t, payload)
        else Nothing
    toHit (Rated time _ value) = Hit time value

-- A local-space narrowphase can round a hit on the enclosing box's face
-- differently from the world-space slab test.
parameterRoundoff :: Double
parameterRoundoff = encodeFloat 16 (1 - floatDigits (0 :: Double))

collect :: (Bounds -> Bool) -> Index a -> [a]
collect = collectWith (const id)

collectWith :: (Int -> a -> b) -> (Bounds -> Bool) -> Index a -> [b]
collectWith project keep (Index root) = maybe [] (`visit` []) root
  where
    visit tree rest
      | keep (treeBounds tree) = case tree of
          Branch _ left right -> visit left (visit right rest)
          Leaf _ entries -> foldr emit rest entries
      | otherwise = rest
    emit (Entry box ordinal value) rest
      | keep box = project ordinal value : rest
      | otherwise = rest

data Rated cost a = Rated !cost !Int a

-- Visit the nearer child first, then check the farther child's lower
-- bound against the updated best score. Buckets amortize hierarchy visits.
bestCandidate
  :: Ord cost
  => (Bounds -> Maybe bound)
  -> (bound -> cost)
  -> (bound -> a -> Maybe (cost, b))
  -> Index a
  -> Maybe (Rated cost b)
bestCandidate measure optimistic score (Index root) = do
  tree <- root
  bound <- measure (treeBounds tree)
  descend bound tree Nothing
  where
    descend bound tree best
      | canImprove (optimistic bound) best = case tree of
          Leaf _ entries -> Foldable.foldl' consider best entries
          Branch _ left right -> children left right best
      | otherwise = best
    children left right best = case (measure (treeBounds left), measure (treeBounds right)) of
      (Just a, Just b)
        | optimistic a <= optimistic b -> descend b right (descend a left best)
        | otherwise -> descend a left (descend b right best)
      (Just a, Nothing) -> descend a left best
      (Nothing, Just b) -> descend b right best
      (Nothing, Nothing) -> best
    consider best (Entry box ordinal value) = case measure box of
      Just bound | canImprove (optimistic bound) best -> case score bound value of
        Just (distance, payload) -> choose (Rated distance ordinal payload) best
        Nothing -> best
      _ -> best
    canImprove lowerBound best = case best of
      Nothing -> True
      Just (Rated distance _ _) -> lowerBound <= distance
    choose candidate@(Rated a first _) best = case best of
      Just (Rated b second _) | (b, second) <= (a, first) -> best
      _ -> Just candidate

pack :: Int -> [Entry a] -> Maybe (Tree a)
pack _ [] = Nothing
pack count entries@(first : rest)
  | count <= 8 = makeLeaf entries
  | otherwise = makeBranch (pack half left) (pack (count - half) right)
  where
    axis = longestAxis (envelope centreBox first rest)
    centreBox entry = let middle = centre (entryBounds entry) in Bounds middle middle
    half = count `quot` 2
    (left, right) = splitAt half (sortOn (coordinate axis . centre . entryBounds) entries)

makeLeaf :: [Entry a] -> Maybe (Tree a)
makeLeaf [] = Nothing
makeLeaf entries@(first : rest) = Just (Leaf (envelope entryBounds first rest) entries)

envelope :: (a -> Bounds) -> a -> [a] -> Bounds
envelope boxOf first = Foldable.foldl' (\acc item -> joined acc (boxOf item)) (boxOf first)

makeBranch :: Maybe (Tree a) -> Maybe (Tree a) -> Maybe (Tree a)
makeBranch (Just left) (Just right) =
  Just (Branch (joined (treeBounds left) (treeBounds right)) left right)
makeBranch (Just left) Nothing = Just left
makeBranch Nothing right = right

treeBounds :: Tree a -> Bounds
treeBounds (Leaf box _) = box
treeBounds (Branch box _ _) = box

entryBounds :: Entry a -> Bounds
entryBounds (Entry box _ _) = box

checkedEntry :: Int -> (Bounds, a) -> Maybe (Entry a)
checkedEntry ordinal (box, value) = do
  normalized <- ordered box
  pure (Entry normalized ordinal value)

ordered :: Bounds -> Maybe Bounds
ordered (Bounds a b)
  | finitePoint a && finitePoint b = Just (Bounds (componentwise min a b) (componentwise max a b))
  | otherwise = Nothing

joined :: Bounds -> Bounds -> Bounds
joined (Bounds a b) (Bounds c d) = Bounds (componentwise min a c) (componentwise max b d)

componentwise :: (Double -> Double -> Double) -> V3 -> V3 -> V3
componentwise f (V3 x y z) (V3 a b c) = V3 (f x a) (f y b) (f z c)

centre :: Bounds -> V3
centre (Bounds lo hi) = componentwise (\a b -> a / 2 + b / 2) lo hi

data Axis = X | Y | Z

longestAxis :: Bounds -> Axis
longestAxis (Bounds (V3 x y z) (V3 a b c))
  | dx >= dy && dx >= dz = X
  | dy >= dz = Y
  | otherwise = Z
  where
    dx = a - x
    dy = b - y
    dz = c - z

coordinate :: Axis -> V3 -> Double
coordinate X (V3 x _ _) = x
coordinate Y (V3 _ y _) = y
coordinate Z (V3 _ _ z) = z

touches :: Bounds -> Bounds -> Bool
touches (Bounds (V3 x y z) (V3 a b c)) (Bounds (V3 u v w) (V3 p q r)) =
  x <= p && u <= a && y <= q && v <= b && z <= r && w <= c

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

finitePoint :: V3 -> Bool
finitePoint (V3 x y z) = finite x && finite y && finite z

data Distance = Metres !Double | BeyondDoubleRange !Double
  deriving (Eq, Ord)

distanceTo :: V3 -> Bounds -> Distance
distanceTo point box@(Bounds lo hi)
  -- Quarter-scale gaps still preserve the order of distances whose full
  -- magnitude exceeds the largest finite Double.
  | isInfinite distance = BeyondDoubleRange (boxDistance (quarter point) (Bounds (quarter lo) (quarter hi)))
  | otherwise = Metres distance
  where
    distance = boxDistance point box
    quarter = scale 0.25

boxDistance :: V3 -> Bounds -> Double
boxDistance (V3 x y z) (Bounds (V3 minX minY minZ) (V3 maxX maxY maxZ))
  | major == 0 || isInfinite major = major
  | major > 1e150 || major < 1e-150 =
      let a = dx / major
          b = dy / major
          c = dz / major
      in major * sqrt (a*a + b*b + c*c)
  | otherwise = sqrt (dx*dx + dy*dy + dz*dz)
  where
    dx = gap minX maxX x
    dy = gap minY maxY y
    dz = gap minZ maxZ z
    major = max dx (max dy dz)
    gap lo hi point = max 0 (max (lo - point) (point - hi))

validPlane :: Plane -> Bool
validPlane (Plane normal offset) = finitePoint normal && normal /= V3 0 0 0 && finite offset

facesBox :: Plane -> Bounds -> Bool
facesBox (Plane (V3 x y z) offset) (Bounds (V3 u v w) (V3 a b c))
  | finite test = test >= 0
  | otherwise = toRational x * toRational px + toRational y * toRational py
              + toRational z * toRational pz + toRational offset >= 0
  where
    px = if x >= 0 then a else u
    py = if y >= 0 then b else v
    pz = if z >= 0 then c else w
    test = x*px + y*py + z*pz + offset

clipSegment :: V3 -> V3 -> Bounds -> Maybe SegmentInterval
clipSegment (V3 x y z) (V3 u v w) (Bounds (V3 a b c) (V3 p q r)) =
  clipAxis x u a p (SegmentInterval 0 1) >>= clipAxis y v b q >>= clipAxis z w c r

clipAxis :: Double -> Double -> Double -> Double -> SegmentInterval -> Maybe SegmentInterval
clipAxis start end lo hi previous
  | start <= end = increasing start end lo hi
  | otherwise = increasing (-start) (-end) (-hi) (-lo)
  where
    increasing from to low high
      | to < low || high < from = Nothing
      | enter <= leave = Just (SegmentInterval enter leave)
      | otherwise = Nothing
      where
        enter = if from < low then max (entryTime previous) (fraction low) else entryTime previous
        leave = if high < to then min (exitTime previous) (fraction high) else exitTime previous
        -- Scaling avoids overflow for a segment spanning the finite Double range.
        delta = to - from
        fraction point
          | isInfinite delta = (point / 2 - from / 2) / (to / 2 - from / 2)
          | otherwise = (point - from) / delta
