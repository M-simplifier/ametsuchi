-- Run from a checkout with runghc -XGHC2021 -isrc examples/MovingDeck.hs
-- A maintenance raft turns while a worker stands on it. The boot print
-- remains on the deck. A second mark on the bank recovers in the wind.
module Main (main) where

import qualified Ametsuchi.Surface as S
import qualified Ametsuchi.Placement as P
import qualified Ametsuchi.Trail as T

main :: IO ()
main = either fail (mapM_ putStrLn) example

example :: Either String [String]
example = do
  let top = S.flat "raft" (-2,0.8,0) (1,0.6) S.Rectangle () :: S.Surface String Double ()
      need why = maybe (Left why) Right
      checked result = either (Left . show) Right result
  raft <- need "invalid raft" (P.box 0.8 top)
  moved <- need "invalid mooring" (P.moveBox (2,0.8,0) (pi/2) raft)
  boot <- need "missed deck" (T.contact 0.001 top (-1.5,0.8,0.25))
  let deck = P.boxSurface moved
  motion <- need "lost support" (T.carry 2 top deck boot)
  printAt <- need "lost mark" (T.reproject deck boot)
  bank <- need "invalid bank chart" (T.localContact "bank" (-3,1))
  grass <- checked (T.newTrail 0.25 0.025)
  worn <- checked (T.recordMany [T.Step 'A' 1 bank 0.4,T.Step 'B' 4 bank 0.4] grass)
  -- Between seconds 4 and 10, recovery runs twice as quickly.
  let exposure t = t + max 0 (min t 10 - 4)
  wear <- checked (T.wearAt (exposure 10) bank worn)
  let sight = P.boxHit (2,0.4,2) (2,0.4,-2)
  pure [ "Foot at arrival: " ++ show (S.landing motion)
       , "Mark after liftoff: " ++ show printAt
       , "Sight before and after: " ++ show (sight raft, sight moved)
       , "Bank wear at 10 seconds: " ++ show wear ]
