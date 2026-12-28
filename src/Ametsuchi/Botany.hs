-- | A small, renderer-independent plant skeleton. Coordinates are metres
-- relative to the foot of the tree. Y up, positive yaw turns +Z toward +X.
module Ametsuchi.Botany
  ( Detail(..), Habit(..), broadleaf, Site(..), Tree(..), Branch(..), Crown(..)
  , grow, Sprig(..), scatter
  ) where

import Ametsuchi.Generator.Common (mixWord)
import Data.Bits (shiftR)
import Data.Word (Word64)

data Detail = Far | Mid | Near deriving (Eq, Ord, Show, Enum, Bounded)

-- | Relative breadth, trunk radius / height, upward reach, irregularity
-- and foliage multiplier. Set leafScale to zero for a bare silhouette.
data Habit s = Habit
  { spread :: !s, girth :: !s, lift :: !s, crook :: !s, leafScale :: !s }
  deriving (Eq, Show)

broadleaf :: Fractional s => Habit s
broadleaf = Habit 1 0.037 0.6 0.6 1

-- | Nominal height, maturity (0..1), prevailing lean and direction to
-- light. Both vectors point towards growth in XZ, usually of length 0..1.
data Site s = Site
  { height :: !s, maturity :: !s, lean :: !(s,s), light :: !(s,s) }
  deriving (Eq, Show)

type Point s = (s,s,s)

data Tree s = Tree { branches :: [Branch s], crowns :: [Crown s] }
  deriving (Eq, Show)

-- | Each tapered segment starts exactly at its parent's end. Level 0 is
-- the leader. IDs are local to a tree and stable across detail levels.
data Branch s = Branch
  { branchId :: !Int, parentId :: !(Maybe Int), level :: !Int
  , start :: !(Point s), end :: !(Point s), baseRadius :: !s, tipRadius :: !s }
  deriving (Eq, Show)

-- | Oriented ellipsoid attached to a terminal branch. Radii are half axes.
data Crown s = Crown
  { tipId :: !Int, centre :: !(Point s), radii :: !(Point s), yaw :: !s }
  deriving (Eq, Show)

data Sprig s = Sprig { offset :: !(s,s), turn :: !s, size :: !s }
  deriving (Eq, Show)

-- Independent channels per branch: pruning one fork never rerolls another.
draw :: Fractional s => Int -> Int -> s
draw seed i = unit (mixWord (fromIntegral seed + 0x9e3779b97f4a7c15 * fromIntegral i))

unit :: Fractional s => Word64 -> s
unit word = fromIntegral (word `shiftR` 40) / 16777216

-- | Walk a leader and alternate its side shoots around the light.
-- The cross-sectional area at each fork is shared by its two children.
-- A coarser tree keeps the inner branches and puts larger clusters at
-- the new tips. Cache each tree by seed, habit, site and detail.
-- Non-finite inputs or non-positive height, width or girth yield no tree.
grow :: RealFloat s => Detail -> Int -> Habit s -> Site s -> Tree s
{-# SPECIALIZE grow :: Detail -> Int -> Habit Float -> Site Float -> Tree Float #-}
{-# SPECIALIZE grow :: Detail -> Int -> Habit Double -> Site Double -> Tree Double #-}
grow detail seed (Habit width thick up bend foliage) (Site h age (wx,wz) (lx,lz))
  | not (all finite [width,thick,up,bend,foliage,h,age,wx,wz,lx,lz])
    || h <= 0 || width <= 0 || thick <= 0 || foliage < 0 = Tree [] []
  | otherwise = Tree (map fst nodes) [c | (_,Just c) <- nodes]
 where
  nodes = stem 0 Nothing (0,0,0) (h * thick * (0.55 + 0.5*a) * (0.88 + 0.24*r 1))
  a = sat age
  r = draw seed
  jitter i = 2*r i - 1
  n = 5 + floor (3*r 2)
  phase = 2*pi*r 3
  first = 0.39 - 0.13*a + 0.065*jitter 4
  depth = 1 + fromEnum detail
  -- Deform growth space once at each endpoint. Wind affects the trunk,
  -- directed light bends the young tips most strongly.
  point x y z = (h*(x + drift wx lx), h*y, h*(z + drift wz lz))
    where drift w l = w*y*(0.32 + 0.32*y) + l*y*y*y*(0.53 - 0.22*a)
  stem i parent p radius
    | i == n = [(branch, leaf key q angle 0.155)]
    | otherwise = (branch,Nothing) :
        (shoot 1 1 (x,y,z) q angle reach rise (tip*share) ++
         stem (i+1) (Just key) q (tip * complement share))
   where
    key = 16*i
    j = 32*key + 16
    t = fromIntegral i / fromIntegral (n-1)
    y | i == n = 0.91
      | otherwise = first + (0.76-first)*t + 0.014*jitter j
    wobble = (0.014 + 0.062*a) * sat bend
    x = wobble*jitter (j+1)
    z = wobble*jitter (j+2)
    q = point x y z
    tip = radius * (if i == n then 0.32 else 0.91)
    branch = Branch key parent 0 p q radius tip
    angle = phase + fromIntegral i*2.39996323 + 0.38*jitter (j+3)
    share = 0.51 + 0.12*r (j+4)
    reach = width*(0.13+0.088*a)*(1-0.42*t)*(1+0.26*jitter (j+5))
    rise = (0.08 + 0.14*sat up - 0.045*a + 0.045*jitter (j+6))*(1-0.49*t)
    -- Each leader station owns a small binary heap of branch IDs.
    shoot b k (u,v,w) from heading run climb rad
      | k == depth = [(segment, leaf ident to heading extent)]
      | otherwise = (segment,Nothing) : (fork (2*b) (-1) f ++ fork (2*b+1) 1 (complement f))
     where
      ident = key+b
      idx = 32*ident
      tipR = rad*(0.68 + 0.14*r idx)
      segment = Branch ident (Just (key+b `div` 2)) k from to rad tipR
      nextX = u + run*sin heading
      nextZ = w + run*cos heading
      nextY = v + climb
      to = point nextX nextY nextZ
      f = 0.58 + 0.18*r (idx+1)
      extent = (0.106 + 0.043*a)*(1.6 ** (fromIntegral (1-k)/2))*(1+0.22*jitter (idx+2))
      fork child sign proportion =
        let channel = 32*(key+child)
            turnBy = 0.45 + 0.62*r (channel+3) + sat bend*0.22
            distance = run*(0.52 + 0.26*r (channel+4))
            gain = climb*0.61 + 0.046*jitter (channel+5)
        in shoot child (k+1) (nextX,nextY,nextZ) to (heading+sign*turnBy)
             distance gain (tipR*proportion)
  leaf ident p angle extent
    | foliage == 0 = Nothing
    | otherwise = Just (Crown ident p (s*0.86, s*(0.92-0.22*a), s*1.14) angle)
    where s = h*foliage*extent
  complement q = sqrt (1-q*q)
  sat = max 0 . min 1

-- | A progressive sequence of points in an ellipse. A smaller count is
-- an exact prefix. Reject points on unsuitable ground in the application.
-- Orientations are radians, size is a multiplier in [0.7,1.3].
scatter :: RealFloat s => Int -> Int -> (s,s) -> [Sprig s]
{-# SPECIALIZE scatter :: Int -> Int -> (Float,Float) -> [Sprig Float] #-}
{-# SPECIALIZE scatter :: Int -> Int -> (Double,Double) -> [Sprig Double] #-}
scatter seed count (rx,rz)
  | count <= 0 || not (finite rx && finite rz && rx > 0 && rz > 0) = []
  | otherwise = map plant [0 .. count-1]
 where
  phase = mixWord (fromIntegral seed)
  plant i = Sprig (rx*(radius*sin theta),rz*(radius*cos theta))
                   (2*pi*draw seed (2*i+1)) (0.7+0.6*draw seed (2*i+2))
   where
    j = fromIntegral i
    radius = sqrt (unit (phase + j*0xc13fa9a902a6328f))
    theta = 2*pi*unit (mixWord phase + j*0x91e10da5c79e7b1d)

finite :: RealFloat s => s -> Bool
finite x = not (isNaN x || isInfinite x)
