module SeamTests (tests) where

import qualified Ametsuchi.Atlas as A
import qualified Ametsuchi.Atlas.Seam as S
import qualified Ametsuchi.Surface as D
import qualified Ametsuchi.Surface.Ride as R
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (isNothing)

check :: String -> Bool -> IO ()
check msg ok = unless ok (fail msg)

require :: String -> Maybe a -> IO a
require msg = maybe (fail msg) pure

tests :: IO ()
tests = do
  -- Numeric order A,B,C. Journey C,A,B. The first stop has a second sheet.
  let bands = A.Band 'B' 20 30 () :| [A.Band 'A' 1 12 (),A.Band 'C' 4000 4096 ()]
        :: NonEmpty (A.Band Char Float ())
      order = 'C' :| "AB"
  a <- either (fail . show) pure (A.atlas bands order)
  ab <- require "join" (S.pair a 'A' 'B')
  ca <- require "join over a numeric gap" (S.pair a 'C' 'A')
  check "only a successor" (all (isNothing . uncurry (S.pair a))
                              [('A','C'),('C','B'),('A','A'),('A','?')])
  check "a measured cut rejects NaN" (isNothing (S.pairAt a 'A' 'B' (0,0,0/0) (0,0,4)))
  forM_ [ab,ca] $ \s -> do
    let back = S.inverse s
    check "inverse" (S.inverse back == s && S.target back == S.source s)
    forM_ [-16..16 :: Int] $ \i -> do
      let z = 3 + fromIntegral i/8
      check "agrees with raw crossing"
        (A.crossing a (S.source s) (S.target s) z == Just (S.station s z))
      check "round trip" (S.station back (S.station s z) == z)
  let ac = S.inverse ca
  check "cut belongs to forward side"
    (S.arrival ca 4096 == Just 1 && S.arrival ca 4095 == Nothing && S.arrival ac 1 == Nothing)
  check "tiny reverse motion survives a power of two"
    (S.station ac 0.99999 == 4096 && S.arrival ac 0.99999 == Just (4096-1/4096))
  check "invalid station" (S.arrival ca (1/0) == Nothing && S.arrival ac (0/0) == Nothing)
  -- A unit-centred departure has much finer spacing than a distant arrival.
  forM_ [(-4096),(-315),315,4096] $ \edge -> do
    s <- require "reverse near a large cut" (S.pairAt a 'C' 'A' (0,0,edge) (0,0,0))
    r <- require "reverse accepted" (S.arrival (S.inverse s) (-1e-8))
    check "reverse owns the previous Float" (r < edge && (r+edge)/2 == edge)
  side <- require "offset frames" (S.pairAt a 'A' 'B' (2,1,12) (7,5,40))
  let plank = D.flat (2::Int) (2,1,11.5) (4,2) D.Rectangle "oak"
      moved = plank { D.centreZ = 12.5 }
      foot = (0.5,0,0.25)
  check "point relative to survey" (S.point side (2.5,1,11.75) == (7.5,5,39.75))
  check "contact rides the same plank"
    (D.toLocal (S.surface side plank) (S.point side (D.toWorld plank foot)) == foot &&
     D.follow 0.25 (S.surface side plank) (S.surface side moved) foot ==
       Just (D.Motion (7.5,5,40.75) (0,0,4)))
  let extent 'C' = (-4,96)
      extent 'A' = (1,12)
      extent _ = (20,30) :: (Float,Float)
  m <- either (fail . show) pure (S.layout a extent)
  check "one mark for both endpoints"
    (S.project m 'C' 96 == Just 100 && S.project m 'A' 1 == Just 100 &&
     S.unproject m 100 == Just ('A',1) && S.unproject m 111 == Just ('B',20))
  forM_ [0..120 :: Int] $ \i -> do
    let x = fromIntegral i
        want | i < 100 = ('C',x-4)
             | i < 111 = ('A',x-99)
             | otherwise = ('B',x-91)
    check "map oracle" (S.unproject m x == Just want && uncurry (S.project m) want == Just x)
  check "no end owner" (S.unproject m 121 == Nothing && S.unproject m (-1) == Nothing &&
                        S.project m 'C' 97 == Nothing && S.project m 'A' (0/0) == Nothing)
  check "bad extent" (isLeft (S.layout a (const (0,0::Float))) &&
                      isLeft (S.layout a (\k -> if k=='C' then (0,1e30) else extent k)))
  rideTests

rideTests :: IO ()
rideTests = do
  let sheet t x z = 2*t + 3*x - z :: Double
      at y = (0,y,0) :: (Double,Double,Double)
      run = R.step sheet 0 0.5
  s <- require "moving slope" (run (at 1) (1,2,1))
  check "moving height and gaps" (R.startHeight s == 0 && R.endHeight s == 3 &&
                                   R.startGap s == 1 && R.endGap s == -1 && R.rise s == 6)
  check "landing from above" (R.lands 0 0 s)
  up <- require "from below" (run (at (-1)) (at 2))
  check "underside" (not (R.lands 0 0 up || R.lands 2 2 up))
  crest <- require "rising sheet" (run (at 0.5) (at 0.5))
  check "crest catches a stationary foot" (R.lands 0 0 crest && R.rise crest == 2)
  hovering <- require "near miss" (run (at 1) (at 1.125))
  check "explicit leeway" (not (R.lands 0 0 hovering) && R.lands 0 0.125 hovering &&
                           not (R.lands (-1) 0.125 hovering))
  check "no ghost support" (R.step sheet 0 0 (at 0) (at 1) == Nothing &&
    R.step sheet 1 0 (at 0) (at 1) == Nothing && run (at (1/0)) (at 1) == Nothing &&
    R.stepMaybe (\t _ _ -> if t>0 then Nothing else Just 0) 0 1 (at 0) (at 1) == Nothing)
  -- Material moves one metre east per second. Its vertical rate is 2+3=5.
  check "material drift cancels in world-frame contact"
    (R.tangentRise (2,2) (3,(-3,1,1),(1,5,0)) == Just (R.rise s))
  check "vertical tangent" (R.tangentRise (2,2) (3,(1,0,0),(1,0,0)) == (Nothing :: Maybe Float))
  -- Both endpoints clear the wave. The first half step still catches it.
  let pulse t _ _ = sin (pi*t) ^ (2 :: Int)
      probe t = require "pulse" (R.step pulse 0 t (at 0.5) (at 0.5))
  whole <- probe 1
  half <- probe 0.5
  check "a two-sample test is local" (not (R.lands 0 0 whole) && R.lands 0 0 half)
