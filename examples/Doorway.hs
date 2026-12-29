-- runghc -XGHC2021 -isrc examples/Doorway.hs
module Main where

import Ametsuchi.Masonry qualified as M
import Ametsuchi.Volume qualified as V

-- Keep only clear exits with a flat supporting face at the feet.
-- A game also checks terrain, permissions and reachability here.
supported :: V.Body Float -> [(String,V.Volume Float)] -> V.Point Float -> Bool
supported traveller scene p@(x,y,z) =
  V.free traveller p scene &&
  case V.sweep traveller p (x,y-0.1,z) scene of
    V.Hit _ 0 (0,1,0) -> True
    _ -> False

main :: IO ()
main = do
  Just walker <- pure (V.body 0.3 1.7 0.3)
  Just house <- pure (V.block (-2,0,-3) (2,4,3))
  Just gate <- pure (V.wall 32 (M.Opening 1 1.4 0.6) 4 3 0.4)
  Just tower <- pure (V.prism [(2,0),(0,2),(-2,0),(0,-2)] 0 5)
  let scene = [("house",house), ("gate",V.translate (6,0,0) gate),
               ("tower",V.translate (12,0,0) tower)]
      move p q = V.sweep walker p q scene
      inside = (0,3,0)
  print (move (0,8,0) (0,0,0))          -- roof halfway down
  print (move (6,0,-2) (6,0,2))         -- through the passage
  print (move (6.6,0,-2) (6.6,0,2))     -- one shoulder clips the arch
  print (move (16,1,4) (12,1,0))        -- diagonal outward normal
  print (move inside (0,5,0))           -- already inside
  print (filter (supported walker scene) (V.exits walker inside scene))
  print (length (V.triangles gate))     -- draw the queried shape
