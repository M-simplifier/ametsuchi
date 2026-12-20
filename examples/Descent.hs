-- | How much room does a descending path need before the camera loses
-- a courier? Keep the camera fixed, then keep the landscape fixed.
module Main (main) where

import Ametsuchi.Ground qualified as G
import Ametsuchi.Observe
  ( Observation (..), expect, matches, searchInputs, searchWorlds
  , witnessInput, witnessWorld )
import Ametsuchi.Types (V3 (..))
import Control.Monad (unless)
import Data.List (minimumBy)
import Data.Ord (comparing)
import GroundSight (View (..), Clearance (..), groundSight)

-- A smooth drop to the quay. Every length preserves both level ends.
quay :: Double -> G.Ground Double
quay len = G.ground (\x _ -> let t = min 1 (max 0 (-x / len))
                            in Just (5 * t*t * (3-2*t)))

-- Each candidate gets its own camera and courier trajectory. Reusing
-- heights recorded on the original ground would measure another walk.
walk :: Double -> Double -> Either String (Int,Clearance)
walk len trail
  | len<=0 || trail<=0 = Left "A positive slope length and trail are required."
  | otherwise = minimumBy (comparing (margin . snd)) <$> traverse frame [0..160]
  where
    field = quay len
    point x h = case G.sample field x 0 of
      Just y -> Right (V3 x (y+h) 0)
      Nothing -> Left "No ground below this point."
    frame tick = do
      let x = fromIntegral tick / 10 - 12
      from <- point (x-trail) 2.4
      to <- point x 1.2
      result <- runObservation (groundSight 64) field (View from to)
      case result of
        Nothing -> Left "The ray did not sample the quay."
        Just closest -> Right (tick,closest)

main :: IO ()
main = do
  let clear = expect (Observation "keep 15 cm clear"
        (\len trail -> (>=0.15) . margin . snd <$> walk len trail)) True
      lengths = map witnessWorld (matches (searchWorlds 12 [clear] 8 [1..12]))
      trails = map witnessInput (matches (searchInputs 8 [clear] 4 [1..8]))
      flat = View (V3 0 1 0) (V3 2 1 0)
      probe n field = runObservation (groundSight n) field flat
      invalid = G.plane (0/0)
  (tick,lowest) <- either fail pure (walk 4 8)
  putStrLn ("4 m slope, 8 m camera trail, sample " ++ show tick
         ++ ", margin " ++ show (margin lowest) ++ " m")
  putStrLn ("Slope lengths for an 8 m camera trail: " ++ show lengths)
  putStrLn ("Camera trails for a 4 m slope: " ++ show trails)
  unless (lengths == [8..12] && trails == [1..4] && tick == 113 &&
          probe 1 (G.ground (\x _ -> if x==2 then Just 3 else Nothing)) ==
            Right (Just (Clearance (-2) 1 (V3 2 1 0))) &&
          probe 4 (G.plane 0) == Right (Just (Clearance 1 0 (V3 0 1 0))) &&
          probe 4 (G.ground (\_ _ -> Nothing)) == Right Nothing &&
          probe 2 (G.ground (\x _ -> if x==1 then Just 2 else Nothing)) ==
            Right (Just (Clearance (-1) 0.5 (V3 1 1 0))) &&
          either (const True) (const False) (probe 4 invalid) &&
          either (const True) (const False) (probe 0 (G.plane 0))) $
    fail "Unexpected sight result."
