-- | A collection of addressed regions with a separately authored travel order.
-- Physical neighbours need not be narrative neighbours. Gaps may be unowned.
module Ametsuchi.Atlas
  ( Band(..), Atlas, AtlasIssue(..), atlas, address, locate, preceding
  , travel, before, after, crossing, mapBand, mapAtlas
  ) where

import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- | Half-open interval [start,end) along a chosen station axis, in metres.
data Band k s a = Band
  { district :: !k, start :: !s, end :: !s, contents :: a }
  deriving (Eq, Show, Functor)

data Atlas k s a = Atlas
  { byStation :: !(M.Map s k), byKey :: !(M.Map k (Band k s a))
  , travel :: !(NonEmpty k), next :: !(M.Map k k), previous :: !(M.Map k k) }
  deriving (Eq, Show)

data AtlasIssue k = InvalidSpan k | Overlap k k | Duplicate k
                  | RepeatedStop k | MissingStop k | UnknownStop k
  deriving (Eq, Show)

atlas :: (Ord k, RealFloat s) => NonEmpty (Band k s a) -> NonEmpty k
      -> Either (NonEmpty (AtlasIssue k)) (Atlas k s a)
atlas regions order = case NE.nonEmpty issues of
  Just xs -> Left xs
  Nothing -> Right (Atlas stations entries order (M.fromList edges)
                    (M.fromList [(b,a) | (a,b) <- edges]))
  where
    rs = NE.toList regions
    steps = NE.toList order
    edges = zip steps (drop 1 steps)
    stations = M.fromList [(start r, district r) | r <- rs]
    entries = M.fromList [(district r,r) | r <- rs]
    stops = S.fromList steps
    sorted = sortOn start (filter valid rs)
    valid r = finite (start r) && finite (end r) && end r > start r
    issues = [InvalidSpan (district r) | r <- rs, not (valid r)]
          ++ [Overlap (district a) (district b)
             | (a,b) <- zip sorted (drop 1 sorted), end a > start b]
          ++ map Duplicate (duplicates (map district rs))
          ++ map RepeatedStop (duplicates steps)
          ++ map MissingStop (S.toList (M.keysSet entries S.\\ stops))
          ++ map UnknownStop (S.toList (stops S.\\ M.keysSet entries))

duplicates :: Ord a => [a] -> [a]
duplicates = M.keys . M.filter (> (1 :: Int)) . M.fromListWith (+) . map (,1)

finite :: RealFloat a => a -> Bool
finite x = not (isNaN x || isInfinite x)

address :: Ord k => Atlas k s a -> k -> Maybe (Band k s a)
address a k = M.lookup k (byKey a)

-- | Includes the region before a gap, e.g. for a camera trailing a traveller.
preceding :: (RealFloat s, Ord k) => Atlas k s a -> s -> Maybe (Band k s a)
preceding a x
  | finite x = M.lookupLE x (byStation a) >>= address a . snd
  | otherwise = Nothing

locate :: (RealFloat s, Ord k) => Atlas k s a -> s -> Maybe (Band k s a)
locate a x = preceding a x >>= \r -> if x < end r then Just r else Nothing

before, after :: Ord k => Atlas k s a -> k -> Maybe k
before a k = M.lookup k (previous a)
after a k = M.lookup k (next a)

-- | Transfer an offset measured from one seam, preserving small overshoots.
-- Supply a forward or reverse pair of adjacent stops.
crossing :: (Ord k, Num s) => Atlas k s a -> k -> k -> s -> Maybe s
crossing a from to x = do
  f <- address a from
  t <- address a to
  if after a from == Just to then pure (start t + (x - end f))
    else if before a from == Just to then pure (end t + (x - start f))
    else Nothing

mapBand :: (k -> a -> b) -> Band k s a -> Band k s b
mapBand f r = fmap (f (district r)) r

mapAtlas :: (k -> a -> b) -> Atlas k s a -> Atlas k s b
mapAtlas f a = a { byKey = fmap (mapBand f) (byKey a) }
