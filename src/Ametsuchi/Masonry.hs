-- | Windows, passages and kerbs in metres. Y points up, +Z towards
-- the viewer. The origin is the centre of the opening at its foot.
-- Triangle winding is counterclockwise when viewed from outside.
-- Use ordinary finite construction dimensions at local coordinates.
module Ametsuchi.Masonry
  ( Opening(..), Triangle, segments, outline, wall, frame, window, pane
  , portal, curb
  ) where

-- | Clear half width, jamb height and elliptical rise. A zero rise
-- makes a rectangle. A zero jamb gives a half ellipse.
data Opening s = Opening { halfWidth :: !s, jamb :: !s, rise :: !s }
  deriving (Eq, Show)

type Point s = (s,s)
type Vertex s = (s,s,s)
type Triangle s = (Vertex s, Vertex s, Vertex s)

finite :: RealFloat s => s -> Bool
finite x = not (isNaN x || isInfinite x)

positive :: RealFloat s => s -> Bool
positive x = finite x && x > 0

valid :: RealFloat s => Opening s -> Bool
valid (Opening w h r) =
  positive w && h >= 0 && r >= 0 && positive (h+r) && (r == 0 || h+r > h)

-- | Half-turn subdivisions from the largest semi-axis (including trim)
-- and desired maximum chord error. Doubles from 4 to 256. The upper
-- limit takes precedence over the tolerance. Invalid inputs give zero.
segments :: RealFloat s => s -> s -> Int
segments radius tolerance
  | positive radius && positive tolerance = choose 4
  | otherwise = 0
 where
  choose n
    | n >= 256 || radius * (2 * u * u) <= tolerance = n
    | otherwise = choose (2*n)
   where u = sin (pi / (4 * fromIntegral n))

-- Left spring to right spring. Reflect the left half, and construct
-- the three landmarks exactly. The second row maps to a flat lintel.
headings :: RealFloat s => Int -> Opening s -> [(s,s)]
headings n (Opening _ _ r)
  | r == 0 = [(-1,0),(1,0)]
  | otherwise = (-1,0) : left ++ [(0,1)] ++ [(negate x,y) | (x,y) <- reverse left] ++ [(1,0)]
 where
  count = until (>= min n 256) (*2) 4
  left = [(-cos a,sin a) | i <- [1..count `div` 2-1],
                           let a = pi * (fromIntegral i / fromIntegral count)]

profile :: RealFloat s => Int -> Opening s -> s -> [Point s]
profile n o@(Opening w h r) foot =
  (-w,foot) : [(w*x,h+r*y) | (x,y) <- headings n o] ++ [(w,foot)]

-- | Left foot to right foot, without a sill. A positive subdivision
-- request is rounded up to a power of two in [4,256]. Invalid dimensions
-- or a non-positive request give an empty result throughout this module.
outline :: RealFloat s => Int -> Opening s -> [Point s]
outline n o@(Opening w h r)
  | n <= 0 || not (valid o) = []
  | h == 0 = [(w*x,r*y) | (x,y) <- headings n o]
  | otherwise = profile n o 0

-- | A single front-facing sheet at Z = 0.
pane :: RealFloat s => Int -> Opening s -> [Triangle s]
pane n o = case outline n o of
  a:rest -> [(at 0 a,at 0 c,at 0 b) | (b,c) <- pairs rest]
  [] -> []

-- | Through-opening in a rectangular wall. Supply the full wall width,
-- full height, and thickness. Leave material on both sides and above.
wall :: RealFloat s => Int -> Opening s -> s -> s -> s -> [Triangle s]
wall n o width height depth
  | fits n o width height depth = surround True n o width height depth
  | otherwise = []

fits :: RealFloat s => Int -> Opening s -> s -> s -> s -> Bool
fits n o width height depth =
  n > 0 && valid o && all positive [width,height,depth] &&
  width/2 > halfWidth o && height > jamb o + rise o

surround :: RealFloat s => Bool -> Int -> Opening s -> s -> s -> s -> [Triangle s]
surround reveal n o width height depth =
  solid reveal 0 (depth/2) (zip (profile n o 0) outside)
 where
  w = width/2
  outside = (-w,0) : [(w*x,height) | (x,_) <- headings n o] ++ [(w,0)]

enlarge :: RealFloat s => Opening s -> s -> Opening s
enlarge (Opening w h r) t
  | r == 0 = Opening (w+t) (h+t) 0
  | otherwise = Opening (w+t) h (r+t)

-- | Free-standing U-shaped trim. Width grows outwards from the opening.
frame :: RealFloat s => Int -> Opening s -> s -> s -> [Triangle s]
frame n o trim depth = edging False n o trim depth

-- | A complete rim. Its sill extends below the origin by the trim width.
window :: RealFloat s => Int -> Opening s -> s -> s -> [Triangle s]
window n o trim depth = edging True n o trim depth

edging :: RealFloat s => Bool -> Int -> Opening s -> s -> s -> [Triangle s]
edging sill n o t depth
  | n > 0 && all positive [t,depth] && valid o && valid outer =
      solid True 0 (depth/2) (if sill then close rows else rows)
  | otherwise = []
 where
  outer = enlarge o t
  rows = zip (profile n o 0) (profile n outer (if sill then -t else 0))
  close xs = xs ++ take 1 xs

-- | One shell with separate material batches (wall, trim). Arguments
-- after the opening are full width, height, wall depth, trim width
-- and projection on each face (zero for flush). No hidden contact faces.
portal :: RealFloat s => Int -> Opening s -> s -> s -> s -> s -> s
       -> ([Triangle s],[Triangle s])
portal n o width height depth t lip
  | valid o && positive t && lip >= 0 && finite top && fits n outer width height depth =
      (surround False n outer width height depth,
       solid True (depth/2) top (zip (profile n o 0) (profile n outer 0)))
  | otherwise = ([],[])
 where
  outer = enlarge o t
  top = depth/2 + lip

pairs :: [a] -> [(a,a)]
pairs xs = zip xs (drop 1 xs)

at :: s -> Point s -> Vertex s
at z (x,y) = (x,y,z)

-- Each row goes from the inner boundary to the outer boundary.
-- Keep both copies of a zero-height jamb during pairing, then collapse
-- coincident corners. No stitching by coordinate tolerances is needed.
solid :: RealFloat s => Bool -> s -> s -> [(Point s,Point s)] -> [Triangle s]
solid reveal inset d rows = concatMap cell (pairs rows) ++ ends
 where
  tri a b c = [(a,b,c) | a /= b && a /= c && b /= c]
  quad a b c e = tri a b c ++ tri a c e
  side lo hi a b = quad (at lo a) (at lo b) (at hi b) (at hi a)
  outside a b
    | inset == 0 = side (-d) d a b
    | otherwise = side (-d) (-inset) a b ++ side inset d a b
  cell ((a,e),(b,c)) =
    quad (at d a) (at d b) (at d c) (at d e) ++
    quad (at (-d) a) (at (-d) e) (at (-d) c) (at (-d) b) ++
    (if reveal then side (-d) d a b else []) ++ outside c e
  -- Split the outside edge of each foot at the two wall faces.
  foot (a,e) = tri (at (-d) a) (at d e) (at d a) ++
    [t | (lo,hi) <- pairs cuts, t <- tri (at (-d) a) (at lo e) (at hi e)]
   where cuts | inset > 0 && inset < d = [-d,-inset,inset,d]
              | otherwise = [-d,d]
  ends = case (rows,reverse rows) of
    (l:_,r:_) | l /= r -> [(c,b,a) | (a,b,c) <- foot l] ++ foot r
    _ -> []

-- | Extrude a level strip along an open XZ centre line. Full width,
-- height above the ground and samples in path order. Consecutive repeats
-- are ignored. Reversals, mitres longer than four half-widths and locally
-- folded offsets give []. Provide a simple path with clearance between
-- non-neighbouring spans. Global intersections are not tested.
curb :: RealFloat s => s -> s -> [Point s] -> [Triangle s]
curb width height path
  | positive width && positive height && all (\(x,z) -> finite x && finite z) path =
      case traverse normal spans of
        Just ns@(a:as) -> build (a : zipWith join ns as ++ take 1 (reverse ns))
        _ -> []
  | otherwise = []
 where
  ps = foldr dedup [] [(x,-z) | (x,z) <- path]
  dedup p xs@(q:_) | p == q = xs
  dedup p xs = p:xs
  spans = pairs ps
  normal ((x,y),(u,v)) =
    let dx = u-x; dy = v-y; len = sqrt (dx*dx+dy*dy)
    in if positive len then Just (-dy/len,dx/len) else Nothing
  join (x,y) (u,v) =
    let k = 1 + x*u + y*v
    in if k < 0.125 then (0,0) else ((x+u)/k,(y+v)/k)
  row (x,y) (u,v) =
    let dx = width/2*u; dy = width/2*v in ((x-dx,y-dy),(x+dx,y+dy))
  forward ((x,y),(u,v)) ((a,b),(c,d)) =
    let cross (i,j) (k,l) = i*l-j*k
        edge = (u-x,v-y)
    in cross (a-x,b-y) edge > 0 && cross (c-u,d-v) edge > 0 &&
       cross (a-x,b-y) (c-a,d-b) > 0 && cross (c-u,d-v) (c-a,d-b) > 0
  place (x,y,z) = (x,z+height/2,-y)
  build ns
    | all (uncurry forward) (pairs rows) =
        [(place a,place b,place c) | (a,b,c) <- solid True 0 (height/2) rows]
    | otherwise = []
   where rows = zipWith row ps ns
