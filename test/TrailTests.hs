module TrailTests (tests) where

import qualified Ametsuchi.Surface as S
import qualified Ametsuchi.Trail as T
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import qualified Data.List as List

tests :: IO ()
tests = do
  let check name ok = unless ok (fail name)
      get result = either (fail . show) pure result
      require result = maybe (fail "contact") pure result
      deck = S.flat 'a' (0,2,0) (2,1) S.Rectangle () :: S.Surface Char Double ()
      deck' = deck {S.centreX = 8, S.elevation = 3, S.angle = pi/2}
      soil = deck {S.surfaceKey = 'b'}
      foot = T.contact 0.001 deck
      nan = 0/0
      close x y = abs (x-y) < 1e-10
  a <- require (foot (1,2.0005,0))
  b <- require (T.localContact 'b' (1,0))
  check "support owns the mark" (T.contactKey a == 'a' && T.localXZ a == (1,0))
  check "wrong key" (T.reproject soil a == Nothing && T.carry 1 deck soil a == Nothing)
  check "resized" (T.reproject (deck {S.halfWidth = 0.5}) a == Nothing)
  check "edge" (foot (2,2,1) /= Nothing && foot (2.001,2,1) == Nothing)
  check "wrong height" (foot (0,2.01,0) == Nothing)
  check "bad coordinates" (foot (nan,2,0) == Nothing && T.localContact 'a' (0,nan) == Nothing)
  check "ellipse" (T.contact 0 (deck {S.footprint = S.Ellipse}) (2,2,1) == Nothing)
  check "box and ground diverge" (T.reproject deck' a == Just (8,3,-1) &&
                                  T.reproject soil b == Just (1,2,0))
  check "foot and print coincide" (fmap S.landing (T.carry 1 deck deck' a) == T.reproject deck' a)
  check "time zero" (T.carry 0 deck deck' a == Nothing)
  forM_ [0..120 :: Int] $ \i -> do
    let t = fromIntegral i / 120
        pose = deck {S.angle = 4*t, S.centreZ = 30*t, S.elevation = 2+t}
    xyz <- require (T.reproject pose a)
    c <- require (T.contact 0 pose xyz)
    let (u,w) = T.localXZ c
    check "round trip during ride" (close u 1 && close w 0)
  let fresh = T.newTrail 0.5 0.1 :: Either T.TrailError (T.Trail Char Double)
  empty <- get fresh
  check "bad config" (isLeft (T.newTrail 0 1 :: Either T.TrailError (T.Trail Char Double)) &&
                       isLeft (T.newTrail 1 nan :: Either T.TrailError (T.Trail Char Double)))
  check "bad pressure" (T.record (T.Step () 0 a nan) empty == Left T.InvalidPressure)
  check "bad time" (T.wearAt (1/0) a empty == Left T.InvalidTime)
  c <- require (foot (1.1,2,0))
  let steps = [T.Step 'X' 0 a 0.4, T.Step 'Y' 1 c 0.5, T.Step 'X' 1 b 0.1]
  t1 <- get (T.recordMany steps empty)
  w <- get (T.wearAt 1 a t1)
  check "lazy recovery then deposit" (close w 0.8 && T.cellCount t1 == 2)
  check "separate keys" (T.wearAt 1 b t1 == Right 0.1)
  check "last real point" (fmap (map fst) (T.patches 3 t1) == Right [c])
  t2 <- get (T.prune 4 t1)
  check "discard dead only" (T.cellCount t2 == 1 && T.patches 6 t1 == T.patches 6 t2)
  check "cannot rewind" (T.wearAt 3 a t2 == Left T.TimeReversed &&
                         T.record (T.Step () 2 b 1) t2 == Left T.TimeReversed)
  check "replay a branch" (T.recordMany steps empty == Right t1)
  check "saturate then fully recover" ((T.record (T.Step () 1 a 2) t1 >>= T.patches 11) == Right [])
  neg <- require (T.localContact 'a' (-0.25,0))
  pos <- require (T.localContact 'a' (0.25,0))
  origin <- require (T.localContact 'a' (0,0))
  grid <- get (T.record (T.Step () 0 neg 1) empty)
  check "half-open grid" (T.wearAt 0 origin grid == Right 1 && T.wearAt 0 pos grid == Right 0)
  -- Reference model ages every cell at every event, with no spatial index.
  let events = [T.Step i (fromIntegral (i `div` 3) / 8) (if i `mod` 7 < 3 then a else b)
                       (fromIntegral (i `mod` 9 + 1) / 200) | i <- [1..1800 :: Int]]
      expected point = snd (List.foldl' advance (0,0) events)
        where advance (thenT,strength) (T.Step _ t p amount) =
                (t,min 1 (max 0 (strength - (t-thenT)*0.1) + if point == p then amount else 0))
  large <- get (T.recordMany events empty)
  forM_ [a,b] $ \point -> do
    v <- get (T.wearAt 75 point large)
    check "indexed vs eager" (close v (expected point))
  check "bounded" (T.cellCount large == 2)
  let permanent = T.newTrail 1 0 >>= T.record (T.Step () (-1e308) a 0.4)
  check "no decay at extreme dates" ((permanent >>= T.wearAt 1e308 a) == Right 0.4)
