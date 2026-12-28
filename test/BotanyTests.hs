module BotanyTests (tests) where

import Ametsuchi.Botany
import Control.Monad (forM_, unless)
import qualified Data.IntMap.Strict as M

check :: String -> Bool -> IO ()
check name ok = unless ok (fail name)

tests :: IO ()
tests = do
  let garden = Site 6 0.15 (0,0) (0,0) :: Site Float
      make s = grow Near 42 broadleaf s
      left = make garden
      right = make (garden { light = (1,0) })
      sea = make (garden { lean = (1,0) })
      xs tree = [x | Branch _ _ 0 _ (x,_,_) _ _ <- branches tree]
      deltas tree = zipWith (-) (xs tree) (xs left)
  check "repeatable" (make garden == left && grow Near 43 broadleaf garden /= left)
  case (deltas sea,deltas right) of
    (w:_,l:_) -> check "light bends tips later than prevailing lean"
                   (w > 2*l && l > 0 && any (>2) (deltas right))
    _ -> fail "missing leader"
  let bare = grow Near 42 (broadleaf {leafScale = 0}) garden
  check "leafless keeps the skeleton" (branches bare == branches left && null (crowns bare))
  check "invalid site" (null (branches (make (garden {height=0/0}))))
  forM_ [-32..95] $ \seed -> do
    let site = Site 5 0.8 (-0.4,0.3) (0.1,-0.2) :: Site Double
        tree detail = grow detail seed broadleaf site
        wood = branches (tree Near)
    forM_ [Far,Mid,Near] $ \d -> do
      let bs = branches (tree d)
          cs = crowns (tree d)
          children b = [child | child <- bs, parentId child == Just (branchId b)]
          tips = [b | b <- bs, null (children b)]
      check "detail only prunes outer forks" (bs == filter ((<= 1+fromEnum d) . level) wood)
      check "stable root" ([start b | b <- bs, parentId b == Nothing] == [(0,0,0)])
      check "unique connected tapered limbs" (connected M.empty bs)
      check "each terminal carries one cluster"
        (map (\b -> (branchId b,end b)) tips == map (\c -> (tipId c,centre c)) cs)
      forM_ bs $ \b -> case children b of
        [] -> pure ()
        [u,v] -> let ratio c = baseRadius c / tipRadius b
                 in check "fork area" (abs (ratio u ^ (2::Int) + ratio v ^ (2::Int) - 1) < 1e-12)
        _ -> fail "expected a binary fork"
  let bed = scatter 9 100 (3,2) :: [Sprig Float]
  check "smaller planting is a prefix" (take 12 bed == scatter 9 12 (3,2))
  check "empty planting" (null (scatter 3 minBound (1,1) :: [Sprig Float]))
  check "each plant in bed" (length bed == 100 && all inside bed)
 where
  inside (Sprig (x,z) t s) = x*x/9 + z*z/4 <= 1.000001 && t >= 0 && t < 2*pi && s >= 0.7 && s <= 1.3
  connected _ [] = True
  connected seen (b:rest) =
    let follows = case parentId b of
          Nothing -> M.null seen
          Just k -> M.lookup k seen == Just (start b)
    in follows && M.notMember (branchId b) seen && start b /= end b &&
       tipRadius b > 0 && baseRadius b > tipRadius b &&
       connected (M.insert (branchId b) (end b) seen) rest
