module VolumeTests (tests) where

import qualified Ametsuchi.Masonry as M
import qualified Ametsuchi.Volume as V
import Control.Monad (forM_, unless)
import Data.List (sort)
import Data.Maybe (isNothing)

check :: String -> Bool -> IO ()
check name ok = unless ok (fail name)

need :: Maybe a -> IO a
need = maybe (fail "unexpected invalid geometry") pure

near :: Double -> Double -> Bool
near a b = abs (a-b) < 1e-8

-- Signed volume also catches inconsistent winding of the top and bottom.
volume :: [M.Triangle Double] -> Double
volume ts = sum [a*(e*i-f*h) + b*(f*g-d*i) + c*(d*h-e*g)
                | ((a,b,c),(d,e,f),(g,h,i)) <- ts] / 6

tests :: IO ()
tests = do
  b <- need (V.body 0.25 1.5 0.25 :: Maybe (V.Body Double))
  box <- need (V.block (-2,0,-3) (2,4,3))
  let house = [('a',box)]
      run p q = V.sweep b p q house
      start = (0,2,0)
      high = (0,8,0)
      roof = (0,4,0)
  check "six faces" (near (volume (V.triangles box)) 96)
  check "roof" (run high (0,0,0) == V.Hit 'a' 0.5 (0,1,0))
  check "head" (run (0,-3,0) (0,0,0) == V.Hit 'a' 0.5 (0,-1,0))
  check "rest" (V.free b roof house && run roof roof == V.Clear && run roof high == V.Clear)
  check "landing" (run high roof == V.Hit 'a' 1 (0,1,0) &&
                   run roof start == V.Hit 'a' 0 (0,1,0))
  check "slide" (run (-6,4,0) (6,4,0) == V.Clear)
  check "corner tie" (run (3.25,5,0) (1.25,3,0) == V.Hit 'a' 0.5 (0,1,0))
  check "single point graze" (run (3.25,3,0) (1.25,5,0) == V.Clear)
  check "embedded" (run start high == V.Inside 'a' && not (V.free b start house))
  check "body changed" (V.free b (2.25,1,0) house)
  bigger <- need (V.body 0.4 1.5 0.4)
  check "resize requires a new query" (not (V.free bigger (2.25,1,0) house))
  other <- need (V.block (-1,0,-1) (1,5,1))
  check "nearest first" (V.sweep b high (0,0,0) (house ++ [('b',other)]) == V.Hit 'b' 0.375 (0,1,0))
  check "inside beats approaching contact"
    (V.sweep b roof start (house ++ [('b',other)]) == V.Inside 'b')
  let distance (x,y,z) = x*x + (y-2)*(y-2) + z*z
      ps = V.exits b start house
  check "recovery" (length ps == 6 && take 1 ps == [roof] &&
    all (\p -> V.free b p house) ps && sort (map distance ps) == map distance ps &&
    null (V.exits b high house))
  barrier <- need (V.block (1,0,-1) (1.1,4,1))
  let blocked = ('c',barrier) : house
  check "no escape through a second solid" (V.free b (2.25,2,0) blocked &&
    (2.25,2,0) `notElem` V.exits b start blocked)
  let cage = [('c',V.translate p (turn barrier)) |
                (turn,p) <- [(id,(0,0,0)), (id,(-2.1,0,0)),
                             (V.quarterTurn,(0,0,0)), (V.quarterTurn,(0,0,2.1))]]
  cap <- need (V.block (-1,3.7,-1) (1,3.9,1))
  let sealed = house ++ cage ++ [('t',cap),('b',V.translate (0,-3,0) cap)]
  check "no clear axis" (null (V.exits b start sealed))
  let pair = ('b',other) : house
  check "clear both initial overlaps" ((0,5,0) `elem` V.exits b start pair &&
    all (\p -> V.free b p pair) (V.exits b start pair))
  check "invalid" (isNothing (V.body 1 0 (1::Float)) && isNothing (V.block high start)
    && run (0/0,0,0) high == V.Invalid && run start (1/0,0,0) == V.Invalid
    && not (V.free b high [('a',V.translate (0/0,0,0) box)]))
  doorway b
  tower b
  longCrossing

doorway :: V.Body Double -> IO ()
doorway b = do
  let rect = M.Opening 1 2 0
  w <- need (V.wall 8 rect 4 4 0.5)
  let scene = [((),w)]
      cross x y = V.sweep b (x,y,-3) (x,y,3) scene
  check "touch both head and jamb" (cross 0.75 0.5 == V.Clear)
  check "jamb blocks through full thickness" (cross 0.751 0 == V.Hit () (2.5/6) (0,0,-1))
  check "lintel" (cross 0 0.501 == V.Hit () (2.5/6) (0,0,-1))
  check "slide out of passage" (V.sweep b (0,0,0) (1,0,0) scene == V.Hit () 0.75 (-1,0,0))
  check "diagonal passage" (V.sweep b (-1.5,0,-2) (1.5,0,2) scene == V.Clear)
  check "enter through opening then hit reveal"
    (V.sweep b (0,0,-2) (1.5,0,2) scene == V.Hit () 0.5 (-1,0,0))
  check "can retreat towards opening" ((0.75,0,0) `elem` V.exits b (1.1,0,0) scene)
  let turned = [((),V.translate (4,2,-3) (V.quarterTurn w))]
  check "rotated through passage" (V.sweep b (0,2,-3) (8,2,-3) turned == V.Clear &&
    V.sweep b (0,2,-4) (8,2,-4) turned == V.Hit () (3.5/8) (-1,0,0))
  forM_ [4,8,16,64,256] $ \n -> do
    let o = M.Opening 1.25 1.75 1
        profile = M.outline n o
    arch <- need (V.wall n o 4 4 0.35)
    check "shared geometry" (V.triangles arch == M.wall n o 4 4 0.35)
    -- Independent clearance oracle: interpolate the actual chord above
    -- the higher-risk head corner, then move vertically through it.
    forM_ [0,0.1..0.9] $ \x -> do
      let edge = x+0.25
          ys = [y+(v-y)*(edge-u)/(a-u) | ((u,y),(a,v)) <- zip profile (drop 1 profile),
                                          u < edge, edge <= a]
          solids = [((),arch)]
      case (ys,V.sweep b (x,0,0) (x,2,0) solids) of
        ([y],V.Hit () t (nx,ny,nz)) -> do
          check "chord at head" (near (t*2+1.5) y && ny < 0 && nz == 0 && near (nx*nx+ny*ny) 1)
          check "before and after" (V.free b (x,2*t-1e-6,0) solids && not (V.free b (x,2*t+1e-6,0) solids))
          check "recover under arch" (any (\(u,v,z) -> u==x && near v (2*t) && z==0)
                                     (V.exits b (x,2*t+0.05,0) solids))
        _ -> fail "missed arch"

tower :: V.Body Double -> IO ()
tower b = do
  let diamond = [(2,0),(0,2),(-2,0),(0,-2)]
      make xs = V.prism xs 1 6 :: Maybe (V.Volume Double)
  check "invalid rings" (all (isNothing . make)
    [[],[(0,0),(1,1)],[(0,0),(1,0),(2,0),(0,1)],[(0,0),(1,1),(1,0),(0,1)],
     [(0,0),(2,0),(1,0.1),(2,2),(0,2)],diamond++diamond,[(0,0),(1,0),(1/0,2)]])
  check "star" (isNothing (make [(cos t,sin t) | i <- [0,2,4,1,3::Int],
                                 let t = 2*pi*fromIntegral i/5]))
  forM_ [diamond, reverse diamond, diamond++[(2,0)]] $ \xs -> do
    v <- need (make xs)
    let scene = [((),v)]
    check "signed volume" (near (volume (V.triangles v)) 40 && length (V.triangles v) == 12)
    check "broad bounds are not solid" (V.free b (1.7,2,1.7) scene)
    check "tip against body face" (V.sweep b (3,2,0) (0,2,0) scene == V.Hit () 0.25 (1,0,0))
    case V.sweep b (4,2,4) (0,2,0) scene of
      V.Hit () t (x,y,z) -> check "sloping face" (near t 0.6875 && near x (sqrt 0.5) && y==0 && near x z)
      _ -> fail "missing corner"
  forM_ [16,24] $ \n -> do
    let ring = [(3*cos t,3*sin t) | i <- [0..n-1::Int], let t=2*pi*fromIntegral i/fromIntegral n]
    v <- need (make ring)
    let solids = [((),v)]
    check "roof and underside" (V.sweep b (0,8,0) (0,0,0) solids == V.Hit () 0.25 (0,1,0)
      && V.sweep b (0,-1,0) (0,0,0) solids == V.Hit () 0.5 (0,-1,0))
    forM_ ring $ \(x,z) -> do
      let pos t = (x*t,2,z*t)
      case V.sweep b (pos 2) (pos 0) solids of
        V.Hit () t (i,j,k) -> check "radial crossing"
          (x*i+z*k>0 && j==0 && V.free b (pos (2-2*t+1e-5)) solids &&
           not (V.free b (pos (2-2*t-1e-5)) solids))
        _ -> fail "tunnel through prism"

longCrossing :: IO ()
longCrossing = do
  b <- need (V.body 0.01 1 0.01 :: Maybe (V.Body Float))
  v <- need (V.block (-1,0,-0.0001) (1,3,0.0001))
  check "fast crossing in Float" (V.sweep b (0,1,-1e6) (0,1,1e6) [((),v)] ==
    V.Hit () 0.5 (0,0,-1))
