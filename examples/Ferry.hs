-- runghc -XGHC2021 -isrc examples/Ferry.hs
module Main (main) where

import qualified Ametsuchi.Atlas as A
import qualified Ametsuchi.Atlas.Seam as S
import qualified Ametsuchi.Surface as D
import qualified Ametsuchi.Surface.Ride as R
import Control.Monad (unless)
import Data.List.NonEmpty (NonEmpty(..))

data Stop = Cove | Pier deriving (Eq, Ord, Show)

bounds :: Stop -> (Double,Double)
bounds Cove = (1000,1024)
bounds Pier = (-6,14)

band :: Stop -> A.Band Stop Double ()
band key = let (lo,hi) = bounds key in A.Band key lo hi ()

need :: String -> Maybe a -> IO a
need msg = maybe (fail msg) pure

main :: IO ()
main = do
  let order = Cove :| [Pier]
  atlas <- either (fail . show) pure (A.atlas (band <$> order) order)
  cut <- need "neighbour" (S.pair atlas Cove Pier)
  chart <- either (fail . show) pure (S.layout atlas bounds)

  -- The same boat and the same off-centre foot, half a second apart.
  let boat z = D.flat "ferry" (0,0,z) (2,3) D.Rectangle ()
      thenHere = boat 1023.5
      nowThere = boat (-5.5)
      foot = D.toLocal thenHere (0.75,0,1023.5)
  ride <- need "same deck" (D.follow 0.5 (S.surface cut thenHere) nowThere foot)
  old <- need "departure" (S.project chart Cove 1023.5)
  new <- need "arrival" (S.project chart Pier (-5.5))
  unless (new-old == 1 && D.velocity ride == (0,0,2) &&
          S.unproject chart 24 == Just (Pier,-6) &&
          S.point (S.inverse cut) (D.landing ride) == (0.75,0,1024.5))
    (fail "disconnected ferry")
  print (new-old, D.velocity ride)

  -- A wave travels at 2 m/s. A post fixed to the pier sees the water fall.
  -- A passenger moving with the wave stays at exactly the same height.
  let wave t _ z = sin ((z+6.5)-2*t)
      p = S.point cut (D.toWorld thenHere foot)
  post <- need "post" (R.step wave 0 0.5 p p)
  rider <- need "rider" (R.step wave 0 0.5 p (D.landing ride))
  unless (R.rise post < 0 && R.rise rider == 0) (fail "wrong wave phase")
  print (R.rise post, R.rise rider)
