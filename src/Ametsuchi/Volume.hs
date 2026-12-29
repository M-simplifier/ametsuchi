-- | Swept upright boxes against closed building solids. Positions are
-- foot centres in metres, Y up. No frame sampling or time step is used.
module Ametsuchi.Volume
  ( Point, Body, body, Volume, block, prism, wall, translate, quarterTurn, triangles
  , Sweep(..), sweep, free, exits
  ) where

import qualified Ametsuchi.Masonry as M
import Control.Monad (foldM, guard)
import Data.List (sortOn)
import qualified Data.List as List
import Data.Maybe (mapMaybe)

type Point s = (s,s,s)

-- | Horizontal half extents and full height.
data Body s = Body !s !s !s deriving (Eq, Show)

body :: RealFloat s => s -> s -> s -> Maybe (Body s)
body x h z = Body x h z <$ guard (all positive [x,h,z])

-- Each plane points out of the stone. For a polygonal prism we need
-- every facet test. For a convex passage a single failed clearance
-- test places us in the stone. Both are clipped to the outer box.
data Plane s = Plane !(Point s) !(Point s)
data Boundary a = Full | Facets [a] | Passage [a] deriving Functor

-- | A solid with optional through passage. Only rendering forces the mesh.
data Volume s = Solid !(Point s) !(Point s) (Boundary (Plane s)) [M.Triangle s] | InvalidVolume

finite :: RealFloat s => s -> Bool
finite x = not (isNaN x || isInfinite x)

positive :: RealFloat s => s -> Bool
positive x = x > 0 && finite x

valid :: RealFloat s => Point s -> Bool
valid (x,y,z) = finite x && finite y && finite z

ordered :: RealFloat s => Point s -> Point s -> Bool
ordered (x,y,z) (u,v,w) = positive (u-x) && positive (v-y) && positive (w-z)

-- | Minimum and maximum corners. Useful for a sealed building, a flat
-- roof or a lintel. Everything between the six faces is occupied.
block :: RealFloat s => Point s -> Point s -> Maybe (Volume s)
block lo@(x,y,z) hi@(u,v,w) = do
  guard (ordered lo hi)
  pure (Solid lo hi Full mesh)
 where
  a = lo
  b = (u,y,z)
  c = (u,y,w)
  d = (x,y,w)
  e = (x,v,z)
  f = (u,v,z)
  g = hi
  h = (x,v,w)
  quad i j k l = [(i,j,k),(i,k,l)]
  mesh = quad a b c d ++ quad e h g f ++ quad a e f b ++
         quad b f g c ++ quad c g h d ++ quad d h e a

-- | Extrude a strictly convex XZ polygon between two Y elevations.
-- Supply perimeter order in either direction. The first point may
-- be repeated once at the end. Validate once and reuse for queries.
prism :: RealFloat s => [(s,s)] -> s -> s -> Maybe (Volume s)
prism input bottom top = do
  guard (positive (top-bottom))
  (first,rest) <- case input of
    a:as -> Just (a, reverse (dropClosing a (reverse as)))
    [] -> Nothing
  ring <- case rest of
    b:c:_ | side first b c > 0 -> Just (first:rest)
          | side first b c < 0 -> Just (first:reverse rest)
    _ -> Nothing
  let edges = zip ring (drop 1 ring ++ [first])
      (lo,hi) = List.foldl' bounds (first,first) rest
      low = at bottom lo
      high = at top hi
  guard (ordered low high)
  -- Checking every other vertex, rather than just consecutive turns,
  -- also rejects star polygons and repeated trips around the perimeter.
  planes <- traverse (facet ring) edges
  let floorFaces = [(at bottom first, at bottom a, at bottom b)
                   | (a,b) <- edges, a /= first, b /= first]
      roofFaces = [(at top first, at top b, at top a)
                  | (a,b) <- edges, a /= first, b /= first]
      sides (a,b) = [(at bottom a,at top a,at top b),(at bottom a,at top b,at bottom b)]
  pure (Solid low high (Facets planes) (floorFaces ++ roofFaces ++ concatMap sides edges))
 where
  dropClosing a (b:bs) | a == b = bs
  dropClosing _ bs = bs
  at y (x,z) = (x,y,z)
  bounds ((x,z),(u,w)) (a,b) = ((min x a,min z b),(max u a,max w b))
  side (x,z) (u,w) (i,k) = (u-x)*(k-z) - (w-z)*(i-x)
  facet ring (a@(x,z),b@(u,w)) = do
    let dx = u-x
        dz = w-z
        len = sqrt (dx*dx + dz*dz)
        others = filter (\q -> q /= a && q /= b) ring
    guard (positive len && length others == length ring - 2 && all (positive . side a b) others)
    pure (Plane (x,0,z) (dz/len,0,-dx/len))

-- | Same parameters and exact same mesh as 'M.wall'. The cut extends
-- through the full depth. Build once, then use the volume for both queries
-- and drawing. Use 'quarterTurn' for a passage along X.
wall :: RealFloat s => Int -> M.Opening s -> s -> s -> s -> Maybe (Volume s)
wall n opening width height depth = do
  let w = width/2
      d = depth/2
      border = M.outline n opening
  guard (all positive [w,height,d] && not (null border) &&
         w > M.halfWidth opening && height > M.jamb opening + M.rise opening)
  planes <- traverse plane (zip border (drop 1 border))
  pure (Solid (-w,0,-d) (w,height,d) (Passage planes) (M.wall n opening width height depth))
 where
  plane ((x,y),(u,v)) = do
    let dx = u-x
        dy = v-y
        len = sqrt (dx*dx + dy*dy)
    guard (positive len)
    pure (Plane (x,y,0) (dy/len, -dx/len, 0))

-- | A positive quarter turn about Y at the world origin. +Z becomes +X.
quarterTurn :: Num s => Volume s -> Volume s
quarterTurn InvalidVolume = InvalidVolume
quarterTurn (Solid (x,y,z) (u,v,w) planes mesh) =
  Solid (z,y,-u) (w,v,-x) (fmap (\(Plane p n) -> Plane (turn p) (turn n)) planes)
        (map (mapTri turn) mesh)
 where turn (a,b,c) = (c,b,-a)

-- | Translate the geometry and the query together. Use local coordinates
-- where every feature is representable. Non-finite or collapsed bounds
-- invalidate the volume and make queries fail closed.
translate :: RealFloat s => Point s -> Volume s -> Volume s
translate _ InvalidVolume = InvalidVolume
translate (dx,dy,dz) (Solid lo hi planes mesh)
  | ordered a b = Solid a b (fmap (\(Plane p n) -> Plane (move p) n) planes) (map (mapTri move) mesh)
  | otherwise = InvalidVolume
 where
  move (x,y,z) = (x+dx,y+dy,z+dz)
  a = move lo
  b = move hi

mapTri :: (Point s -> Point s) -> M.Triangle s -> M.Triangle s
mapTri f (a,b,c) = (f a,f b,f c)

-- | Outward-wound triangles.
triangles :: Volume s -> [M.Triangle s]
triangles (Solid _ _ _ ts) = ts
triangles InvalidVolume = []

-- | The hit fraction is in [0,1]. The unit normal points out of the
-- obstacle. Initial penetration is distinct from a touch at time zero.
data Sweep k s = Clear | Hit !k !s !(Point s) | Inside !k | Invalid
  deriving (Eq, Show)

-- Open intervals of strict penetration on an infinite line. Using Double
-- for interval arithmetic keeps thin, fast crossings distinct in Float scenes.
data Span s = Span !Double !Double !(Point s)
type D = Point Double

wide :: RealFloat s => Point s -> D
wide (x,y,z) = (realToFrac x,realToFrac y,realToFrac z)

minus :: Num s => Point s -> Point s -> Point s
minus (x,y,z) (u,v,w) = (x-u,y-v,z-w)

dot :: Num s => Point s -> Point s -> s
dot (x,y,z) (u,v,w) = x*u + y*v + z*w

-- Clip to distance + t * rate < 0. Parallel motion on a boundary
-- and zero-length intersections (grazing a corner) do not enter.
clip :: Point s -> Double -> Double -> Span s -> Maybe (Span s)
clip normal distance rate span0@(Span lo hi n)
  | rate == 0 = span0 <$ guard (distance < 0)
  | rate < 0 && t > lo = Span t hi normal <$ guard (t < hi)
  | rate > 0 && t < hi = Span lo t n <$ guard (lo < t)
  | otherwise = Just span0
 where t = -distance/rate

spans :: RealFloat s => Body s -> D -> D -> Volume s -> Maybe [Span s]
spans _ _ _ InvalidVolume = Nothing
spans (Body rx h rz) p@(x,y,z) dir@(dx,dy,dz) (Solid (a,b,c) (u,v,w) planes _) = do
  let low = (a-rx,b-h,c-rz)
      high = (u+rx,v,w+rz)
      (xl,yl,zl) = wide low
      (xh,yh,zh) = wide high
  guard (valid low && valid high)
  let outer = do
        -- Y wins exact ties, then X and Z.
        s <- clip (0,1,0) (y-yh) dy (Span (-1/0) (1/0) (0,0,0))
        clip (0,-1,0) (yl-y) (-dy) s >>=
          clip (1,0,0) (x-xh) dx >>= clip (-1,0,0) (xl-x) (-dx) >>=
          clip (0,0,1) (z-zh) dz >>= clip (0,0,-1) (zl-z) (-dz)
      -- The head corner nearest the stone must clear every outline
      -- edge. Penetration is the union of the failed half spaces,
      -- restricted to the expanded wall. There is no sill at the foot.
      cut box (Plane (i,j,k) normal@(nx,ny,nz)) =
        let anchor = wide (i+signum nx*rx, if ny < 0 then j-h else j, k+signum nz*rz)
            n = wide normal
        in clip normal (dot n (minus p anchor)) (dot n dir) box
  pure $ case outer of
    Nothing -> []
    Just box -> case planes of
      Full -> [box]
      Facets faces -> maybe [] pure (foldM cut box faces)
      Passage edges -> mapMaybe (cut box) edges

-- | Sweep from the first foot position to the second, including an
-- approaching contact at the destination. Moving away or along a face
-- is clear. Initial overlap takes priority. Scene order breaks ties.
sweep :: RealFloat s => Body s -> Point s -> Point s -> [(k,Volume s)] -> Sweep k s
{-# SPECIALIZE sweep :: Body Float -> Point Float -> Point Float -> [(k,Volume Float)] -> Sweep k Float #-}
{-# SPECIALIZE sweep :: Body Double -> Point Double -> Point Double -> [(k,Volume Double)] -> Sweep k Double #-}
sweep traveller start end scene
  | not (valid start && valid end && valid d) = Invalid
  | otherwise = finish (List.foldl' visit (Just Nothing) scene)
 where
  p = wide start
  d = wide end `minus` p
  visit acc (key,v) = do
    best <- acc
    intervals <- spans traveller p d v
    pure $! List.foldl' (choose key) best intervals
  choose key best (Span t stop n)
    | stop <= 0 || t > 1 = best
    | otherwise = case best of
        Just (_,s,_) | s < 0 || s <= t -> best
        _ -> Just (key,t,n)
  finish Nothing = Invalid
  finish (Just Nothing) = Clear
  finish (Just (Just (key,t,n)))
    | t < 0 = Inside key
    | otherwise = Hit key (realToFrac t) n

-- | Whether the body can occupy a pose, including a resting contact.
-- Test the new body here before a resize, checkpoint or respawn.
free :: RealFloat s => Body s -> Point s -> [(k,Volume s)] -> Bool
free traveller p scene = case sweep traveller p p scene of
  Clear -> True
  _ -> False

-- | For an embedded body, find the first free pose along each of the
-- six axes, nearest first. Reject a path that would enter a previously
-- clear obstacle or re-enter one it left. Recheck terrain and footing
-- separately. An empty list is possible even for an embedded body.
exits :: RealFloat s => Body s -> Point s -> [(k,Volume s)] -> [Point s]
exits traveller foot@(precision,_,_) scene
  | not (valid foot) = []
  | otherwise = map snd (sortOn fst (mapMaybe escape directions))
 where
  p = wide foot
  directions = [(0,1,0),(1,0,0),(-1,0,0),(0,0,1),(0,0,-1),(0,-1,0)]
  escape dir = do
    intervals <- traverse (spans traveller p dir . snd) scene
    let (distance,limit) = List.foldl' extent (0,1/0) intervals
    guard (positive distance && distance <= limit)
    let target t = let move a b = realToFrac (a+t*b)
                       (x,y,z) = p
                       (i,j,k) = dir
                   in (move x i,move y j,move z k)
        safe q = dot (wide q `minus` p) dir <= limit && free traveller q scene
        exact = target distance
        -- A rounded sloping contact may still be just inside.
        pad = encodeFloat 1 (1-floatDigits precision) * max 1 (abs (dot p dir) + distance)
        rounded = target (distance+pad)
    if safe exact then pure (distance,exact)
      else (distance,rounded) <$ guard (safe rounded)
  extent (needed,limit) intervals =
    let (end,next) = List.foldl' merge (0,1/0) (sortOn entry intervals)
    in (max needed end,min limit next)
  entry (Span a _ _) = a
  merge acc@(end,next) (Span a b _)
    | b <= 0 = acc
    | a < end = (max end b,next)
    | otherwise = (end,min next a)
