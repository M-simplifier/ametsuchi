module SpatialTests (tests) where

import Ametsuchi.Spatial qualified as Spatial
import Ametsuchi.Types (Bounds (..), V3 (..), plus)
import Control.Monad (forM_, unless)
import Data.List (sort)
import Data.Word (Word64)

tests :: IO ()
tests = do
  let atX x = Bounds (V3 x 0 0) (V3 x 1 1)
      priorities = [30,27..0] ++ [1,4..29]
      ordered = Spatial.build [(atX x,x) | x <- priorities]
      box = Bounds (V3 4 0 0) (V3 27 1 1)
      expected = filter (\x -> 4 <= x && x <= 27) priorities
  equal "selected objects in author order" expected (Spatial.queryInOrder box ordered)
  equal "priority survives refit" expected
    (Spatial.queryInOrder box (Spatial.refit (\x -> (atX (31-x),x)) ordered))
  boundaryCases
  movingObjects
  earliestHits
  compareWithScan

boundaryCases :: IO ()
boundaryCases = do
  let zero = V3 0 0 0
      corner = V3 2 2 2
      cube = Bounds zero corner
      invalid = Bounds zero (V3 (0 / 0) 0 0)
      index = Spatial.build
        [ (Bounds corner zero, "inverted")
        , (cube, "duplicate")
        , (Bounds corner corner, "point")
        , (invalid, "invalid")
        , (Bounds zero (V3 (1 / 0) 0 0), "infinite")
        ]
      everything = ["inverted", "duplicate", "point"]
      empty = Spatial.build ([] :: [(Bounds, Int)])
  equal "empty bounds" Nothing (Spatial.indexBounds empty)
  equal "empty nearest" Nothing (Spatial.nearest zero empty)
  equal "empty ray" Nothing (Spatial.raycast zero corner boundsHit empty)
  equal "corner contact" everything (Spatial.query (Bounds corner corner) index)
  equal "horizontal window through every height" everything (Spatial.queryXZ 2 2 index)
  equal "same enumeration order for all queries" everything (Spatial.queryFrustum [] index)
  equal "closed overlap with reversed corners" True (Spatial.overlaps (Bounds corner zero) (Bounds corner corner))
  equal "invalid overlap" False (Spatial.overlaps cube invalid)
  equal "invalid box query" [] (Spatial.query invalid index)
  equal "invalid nearest point" Nothing (Spatial.nearest (V3 0 (0 / 0) 0) index)
  equal "invalid segment endpoint" [] (Spatial.along zero (V3 0 0 (1 / 0)) index)
  equal "invalid horizontal position" [] (Spatial.queryXZ (0 / 0) 0 index)
  equal "invalid plane" [] (Spatial.queryFrustum [Spatial.Plane zero 0] index)
  equal "invalid radius" [] (Spatial.within zero (-1) index)
  equal "distance zero includes the boundary" everything (Spatial.within corner 0 index)
  equal "distance is to box, not its centre" ["inverted", "duplicate"] (Spatial.within (V3 0 (-1) 0) 1 index)
  equal "frustum planes include tangency" ["inverted", "duplicate"]
    (Spatial.queryFrustum [Spatial.Plane (V3 0 1 0) 0, Spatial.Plane (V3 0 (-1) 0) 0] index)
  equal "zero-length segment" everything (Spatial.along corner corner index)
  equal "segment meets boundary at endpoint" everything (Spatial.along (V3 5 5 5) corner index)
  equal "tangent segment with entry and exit at one corner" everything
    (Spatial.along (V3 1 3 2) (V3 3 1 2) index)
  equal "parallel outside slab" [] (Spatial.along (V3 0 (-1) 0) (V3 2 (-1) 2) index)
  equal "segment excludes continuation" [] (Spatial.along (V3 (-3) 1 1) (V3 (-1) 1 1) index)
  equal "large finite segment keeps precise mid-point" (Just (Spatial.Hit 0.5 "point"))
    (Spatial.raycast (V3 (-1.5e308) 2 2) (V3 1.5e308 2 2) boundsHit
      (Spatial.build [(Bounds corner corner, "point")]))
  equal "small positive gaps remain distinct from zero" []
    (Spatial.within (V3 (-1e-179) 0 0) 1e-180 index)
  let large = Spatial.build [(spanX 1.6e308 1.7e308, "farther"), (spanX 1e308 1.1e308, "closer")]
  equal "nearest can order two gaps beyond Double range" (Just "closer")
    (Spatial.nearest (V3 (-1e308) 0 0) large)

movingObjects :: IO ()
movingObjects = do
  let ground = spanX 0 1
      objects = [(spanX (fromIntegral n) (fromIntegral n + 1), n) | n <- [0 .. 31 :: Int]]
      original = Spatial.buildBy fst objects
      move (box, number)
        | number == 7 = (Bounds (V3 0 0 0) (V3 0 (0 / 0) 0), number)
        | otherwise = (translate (V3 100 0 0) box, number)
      moved = Spatial.refit move original
  equal "old snapshot still readable" [0, 1] (map snd (Spatial.query ground original))
  equal "moved objects leave old area" [] (Spatial.query ground moved)
  equal "moved objects enter new area" [0, 1] (Spatial.query (spanX 100 101) moved)
  equal "refit updates branch envelopes" (Just (spanX 100 132)) (Spatial.indexBounds moved)
  equal "invalid payload drops out of refit" [6, 8] (Spatial.query (spanX 107 108) moved)
  equal "all entries may be dropped" Nothing (Spatial.indexBounds
    (Spatial.refit (\n -> (Bounds (V3 0 0 0) (V3 (0 / 0) 0 0), n)) moved))
  equal "mapping changes payloads without rebuilding bounds" ["0", "1"]
    (Spatial.query (spanX 100 101) (show <$> moved))

earliestHits :: IO ()
earliestHits = do
  let start = V3 0 0 0
      end = V3 100 0 0
      intervals = Spatial.build [(spanX 3 6, ())]
      readInterval interval () = Just (Spatial.Hit (Spatial.entryTime interval) interval)
      index = Spatial.build [(spanX (fromIntegral n) (fromIntegral n + 1), n) | n <- [1 .. 92 :: Int]]
      exactHit _ n
        | n == 2 = Just (Spatial.Hit 0.025 n)
        | n == 3 = Just (Spatial.Hit (-1) n)
        | n >= 47 = error "raycast visited an entire subtree beyond the accepted hit"
        | otherwise = Nothing
      farBoxes = [(spanX x (x + 1), "irrelevant") | x <- [30 .. 42]]
      tied = Spatial.build ([(spanX 0 100, "first"), (spanX (-100) 0, "second")] ++ farBoxes)
  equal "closed box interval" (Just (Spatial.Hit 0.03 (Spatial.SegmentInterval 0.03 0.06)))
    (Spatial.raycast start end readInterval intervals)
  equal "closed interval on a reversed segment" (Just (Spatial.Hit 0.94 (Spatial.SegmentInterval 0.94 0.97)))
    (Spatial.raycast end start readInterval intervals)
  equal "narrowphase decides the hit and prunes distant subtrees" (Just (Spatial.Hit 0.025 2))
    (Spatial.raycast start end exactHit index)
  equal "callback hit outside its AABB interval is rejected" Nothing
    (Spatial.raycast start end (\_ () -> Just (Spatial.Hit 0.02 ())) intervals)
  let roundedTime = 0.03 - 1e-17
  equal "shape contact rounded just below broadphase entry is retained" (Just (Spatial.Hit roundedTime ()))
    (Spatial.raycast start end (\_ () -> Just (Spatial.Hit roundedTime ())) intervals)
  equal "nearest tie is resolved by build order across branches" (Just "first")
    (Spatial.nearest start tied)
  equal "raycast tie is resolved by build order across branches" (Just (Spatial.Hit 0 "first"))
    (Spatial.raycast start end boundsHit tied)

compareWithScan :: IO ()
compareWithScan = do
  let entries = zip (take 257 (sampleBoxes (samples 17))) [0 .. 256 :: Int]
      index = Spatial.build entries
      boxes = take 150 (sampleBoxes (samples 229))
      points = take 160 (samplePoints (samples 81))
      segments = zip points (reverse points)
      refitEntry box = translate (V3 11 0 (-13)) box
      shifted = Spatial.refit (\(box, i) -> (refitEntry box, i)) (Spatial.buildBy fst entries)
  forM_ boxes $ \region -> do
    let expected = [value | (box, value) <- entries, referenceOverlap box region]
        expectedMoved = [value | (box, value) <- entries, referenceOverlap (refitEntry box) region]
    equal "indexed overlap matches scan" (sort expected) (sort (Spatial.query region index))
    equal "refit overlap matches moved scan" (sort expectedMoved) (sort (Spatial.query region shifted))
  forM_ points $ \point@(V3 x _ z) -> do
    let expectedXZ = [value | (Bounds (V3 a _ b) (V3 c _ d), value) <- entries, a <= x, x <= c, b <= z, z <= d]
        ranked = sort [(squaredDistance point box, value) | (box, value) <- entries]
        radius = abs x / 2
        expectedWithin = sort [value | (distance, value) <- ranked, distance <= radius*radius]
        expectedNearest = case ranked of
          (_, first) : _ -> Just first
          [] -> Nothing
    equal "horizontal query matches scan" (sort expectedXZ) (sort (Spatial.queryXZ x z index))
    equal "radius query matches scan" expectedWithin (sort (Spatial.within point radius index))
    equal "closest box matches scan" expectedNearest (Spatial.nearest point index)
  forM_ segments $ \(start, end) -> do
    let ranked = sort [(time, value) | (box, value) <- entries, Just time <- [firstCrossing start end box]]
        expected = sort (map snd ranked)
    equal "segment query matches exact crossing scan" expected (sort (Spatial.along start end index))
    case (ranked, Spatial.raycast start end boundsHit index) of
      ([], Nothing) -> pure ()
      ((exact, value) : _, Just hit) -> do
        equal "first ray candidate matches exact crossing scan" value (Spatial.hitValue hit)
        unless (abs (fromRational exact - Spatial.hitTime hit) <= 1e-15) $
          fail "ray entry time differs from rational reference"
      _ -> fail "raycast and rational reference disagree about whether there is a hit"

boundsHit :: Spatial.SegmentInterval -> a -> Maybe (Spatial.Hit a)
boundsHit interval value = Just (Spatial.Hit (Spatial.entryTime interval) value)

spanX :: Double -> Double -> Bounds
spanX lo hi = Bounds (V3 lo (-1) (-1)) (V3 hi 1 1)

translate :: V3 -> Bounds -> Bounds
translate delta (Bounds lo hi) = Bounds (plus lo delta) (plus hi delta)

referenceOverlap :: Bounds -> Bounds -> Bool
referenceOverlap (Bounds low high) (Bounds from to) =
  and (zipWith (<=) (coords low) (coords to)) && and (zipWith (<=) (coords from) (coords high))

squaredDistance :: V3 -> Bounds -> Double
squaredDistance point (Bounds low high) = sum (zipWith3 gap (coords point) (coords low) (coords high))
  where
    gap coordinate lo hi = let delta = coordinate - min hi (max lo coordinate) in delta * delta

-- Compute possible face intersections as rational parameters, then see
-- whether those points and the two endpoints lie inside all three slabs.
firstCrossing :: V3 -> V3 -> Bounds -> Maybe Rational
firstCrossing from to (Bounds lo hi) = case sort (filter inside candidates) of
  first : _ -> Just first
  [] -> Nothing
  where
    axes = zip (zip (rationalCoords from) (rationalCoords to)) (zip (rationalCoords lo) (rationalCoords hi))
    candidates = 0 : 1 : [(face - a) / (b - a) | ((a, b), (low, high)) <- axes, a /= b, face <- [low, high]]
    inside t = t >= 0 && t <= 1 && all (inSlab t) axes
    inSlab t ((start, end), (low, high)) =
      let n = (1 - t) * start + t * end in low <= n && n <= high

coords :: V3 -> [Double]
coords (V3 x y z) = [x, y, z]

rationalCoords :: V3 -> [Rational]
rationalCoords = map toRational . coords

samples :: Word64 -> [Double]
samples = map (fromIntegral . (`mod` 121) . (`quot` 65536)) . iterate step
  where
    step n = 6364136223846793005 * n + 1442695040888963407

sampleBoxes :: [Double] -> [Bounds]
sampleBoxes (x:y:z:a:b:c:rest) =
  let low = V3 (x - 60) ((y - 60) / 3) (z - 60)
      high = plus low (V3 (a / 8) (b / 12) (c / 8))
  in Bounds low high : sampleBoxes rest
sampleBoxes _ = []

samplePoints :: [Double] -> [V3]
samplePoints (x:y:z:rest) = V3 (x - 60) ((y - 60) / 3) (z - 60) : samplePoints rest
samplePoints _ = []

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal desc expected actual = unless (actual == expected) $
  fail (desc ++ " expected " ++ show expected ++ " but got " ++ show actual)
