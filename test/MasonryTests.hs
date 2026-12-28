module MasonryTests (tests) where

import Ametsuchi.Masonry
import Control.Monad (forM_, unless)
import Data.List (isSubsequenceOf)
import qualified Data.Map.Strict as M

check :: String -> Bool -> IO ()
check what ok = unless ok (fail what)

-- Every edge has exactly one opposite mate, including at the toes of
-- the projecting frame. Signed volume independently checks orientation.
closed :: RealFloat s => [Triangle s] -> Bool
closed ts = not (null ts) && all usable ts && all (== (2,0)) (M.elems counts)
            && sum (map six ts) > 0
 where
  counts = M.fromListWith add
    [(if a<b then (a,b) else (b,a), (1::Int,if a<b then 1::Int else -1))
      | (p,q,r) <- ts, (a,b) <- [(p,q),(q,r),(r,p)]]
  add (n,a) (m,b) = (n+m,a+b)
  usable (a,b,c) = cross (minus b a) (minus c a) /= (0,0,0)
  six (a,b,c) = dot a (cross b c)

minus, cross :: Num s => (s,s,s) -> (s,s,s) -> (s,s,s)
minus (a,b,c) (x,y,z) = (a-x,b-y,c-z)
cross (a,b,c) (x,y,z) = (b*z-c*y,c*x-a*z,a*y-b*x)
dot :: Num s => (s,s,s) -> (s,s,s) -> s
dot (a,b,c) (x,y,z) = a*x+b*y+c*z

volume :: [Triangle Double] -> Double
volume ts = sum [dot a (cross b c) | (a,b,c) <- ts] / 6

tests :: IO ()
tests = do
  let o = Opening 1 2 0.8 :: Opening Double
      flat = Opening 1 2 0 :: Opening Double
      half = Opening 1 0 1 :: Opening Double
      near a b = abs (a-b) < 1e-9
  forM_ [o,flat,half,Opening 1 3 0.05,Opening 0.3 0.1 2] $ \shape ->
    forM_ [4,8,16,64,256] $ \n -> do
      let w = wall n shape 4 5 0.4
          glass = pane n shape
          area (a,b,c) = let (_,_,z) = cross (minus b a) (minus c a) in z/2
          hole = sum (map area glass)
          tag = show (shape,n)
      check ("wall " ++ tag) (closed w && near (volume w) ((20-hole)*0.4))
      check ("frame " ++ tag) (closed (frame n shape 0.12 0.4))
      check ("window " ++ tag) (closed (window n shape 0.12 0.4))
      check "front pane" (all ((>0) . area) glass)
      check "nested subdivision" (outline n shape `isSubsequenceOf` outline (2*n) shape)
      forM_ [0,0.07] $ \lip -> do
        let (stone,trim) = portal n shape 4 5 0.4 0.12 lip
        check ("portal " ++ show lip ++ tag) (closed (stone ++ trim))
        check "portal volume" (near (volume (stone ++ trim))
          (volume w + volume (frame n shape 0.12 (2*lip))))
  check "rectangle" (near (volume (wall 4 flat 4 5 0.4)) 6.4)
  check "semicircle" (abs (volume (wall 256 half 4 5 1) - (20 - pi/2)) < 0.00005)
  check "exact landmarks" (all (`elem` outline 7 o) [(-1,0),(-1,2),(0,2.8),(1,2),(1,0)])
  check "Float portal" (closed (uncurry (++) (portal 32 (Opening 1 2 0.8 :: Opening Float) 4 5 0.3 0.1 0.03)))
  let bend = curb 0.2 0.3 [(0,0),(1,0),(1,0),(1,2)] :: [Triangle Double]
  check "mitred turn" (closed bend && near (volume bend) 0.18)
  check "sharp reversal" (null (curb 1 1 [(0,0),(2,0),(1,0::Double)]))
  check "folded offset" (null (curb 1 1 [(0,0),(0.1,0),(0.1,2::Double)]))
  check "invalid" (null (frame 8 o (-1) 1) && null (wall 16 o 2 5 1)
    && null (outline 8 (Opening 1 0 0 :: Opening Float)) && null (pane 0 o)
    && null (window 8 o (0/0) 1) && null (curb 1 1 [(0,0),(1/0,2::Double)]))
  check "subdivision budget" (segments (1::Float) 0.003 == 32
    && segments (1::Float) 1e-18 == 256 && segments (1::Float) (0/0) == 0)
