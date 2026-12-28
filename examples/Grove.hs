-- runghc -XGHC2021 -isrc examples/Grove.hs
module Main where

import Ametsuchi.Botany qualified as B
import Ametsuchi.Ground qualified as G

-- The same seed in three places. Lean reaches the trunk, light the tips.
sites :: [(String, B.Site Float)]
sites =
  [ ("slope",  B.Site 6 0.8 (0,0)    (0,0))
  , ("cape",   B.Site 6 0.8 (0.72,0) (0,0))
  , ("garden", B.Site 6 0.1 (0,0)    (0.95,0)) ]

-- Scatter locally, then sample the slope. Leave the footpath clear.
flowers :: [(Float,Float,Float)]
flowers =
  let hill = G.cut (\x _ -> abs x < 0.45) (G.ground (\_ z -> Just (0.2*z)))
  in [ (x,y,z) | B.Sprig (x,z) _ _ <- B.scatter 7 32 (2,1)
               , Just y <- [G.sample hill x z] ]

main :: IO ()
main = do
  mapM_ print
    [ (name, detail, length wood, length foliage, map B.end (take 1 wood))
    | (name,site) <- sites, detail <- [B.Far,B.Mid,B.Near]
    , let B.Tree wood foliage = B.grow detail 42 B.broadleaf site ]
  let winter = B.broadleaf {B.leafScale = 0, B.crook = 1}
      bare = B.grow B.Near 11 winter (B.Site 6 1 (-0.3,0.1) (0,0) :: B.Site Float)
  print ("bare", length (B.branches bare), length (B.crowns bare))
  print ("flowers", length flowers, take 3 flowers)
