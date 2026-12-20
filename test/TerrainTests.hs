module TerrainTests (tests) where

import qualified Ametsuchi.Atlas as A
import qualified Ametsuchi.Surface as S
import qualified Ametsuchi.Ground as G
import Control.Monad (unless, forM_)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Either (isLeft)

tests :: IO ()
tests = do
  let assert label ok = unless ok (fail label)
      east = A.Band 'e' 300 310 () :: A.Band Char Float ()
      west = A.Band 'w' 0 40 ()
      mid = A.Band 'm' 100 200 ()
      list = west :| [east,mid]
      order = 'w' :| ['e','m']
  a <- either (fail . show) pure (A.atlas list order)
  assert "overlapping bands" (isLeft (A.atlas (west :| [east,mid {A.end=301}]) order))
  assert "missing stop" (isLeft (A.atlas list ('e' :| ['m'])))
  assert "gaps and seams" (A.locate a 40 == Nothing && A.preceding a 40 == Just west && A.locate a 100 == Just mid)
  assert "skip and reverse" (A.crossing a 'w' 'e' 42 == Just 302 && A.crossing a 'e' 'w' 301 == Just 41)
  assert "reject non-adjacent" (A.crossing a 'w' 'm' 40 == Nothing)
  let floor1 = S.flat 'f' (0,1,0) (2,1) S.Ellipse () :: S.Surface Char Double ()
      floor2 = S.flat 'b' (0,3,0) (1,2) S.Rectangle ()
      floor3 = floor1 { S.angle = pi/2, S.centreX = 5 }
  assert "rim" (S.supports 0 2 0 floor1 && not (S.supports 0 2 1 floor1))
  assert "choose lower" (S.nearestBelow 0 (0,2,0) [floor2,floor1] == Just floor1)
  assert "reject unrelated" (S.follow 1 floor1 floor2 (0,0,0) == Nothing)
  assert "follow local" (fmap S.landing (S.follow 1 floor1 floor3 (1,0,0)) == Just (5,1,-1))
  let far = S.flat 'x' (13000,5,15500) (3,3) S.Rectangle () :: S.Surface Char Float ()
      now = far { S.angle = 0.0001 }
      dt = 1/120
      contact = (1,0,2)
  assert "subpixel displacement at long range" (S.toWorld far contact == S.toWorld now contact)
  case S.follow dt far now contact of
    Just (S.Motion _ (dx,dy,dz)) -> assert "local velocity survives large translation"
      (abs (dx-0.0239994) < 1e-6 && dy == 0 && abs (dz+0.0120012) < 1e-6)
    Nothing -> fail "lost contact"
  let assembly = S.layers [S.region (const [floor1]), S.region (const [floor2])]
  assert "order" (map S.surfaceKey (S.sampleRegion assembly ()) == "fb")
  p <- either fail pure (G.profile (G.Knot 0 0 0 2 :| [G.Knot 10 2 4 3] :: NonEmpty (G.Knot Double)))
  let road = G.ribbon id p
  assert "hole" (G.sample road 0 11 == Nothing)
  assert "centre" (G.sample road 1 5 == Just 2)
  assert "feather" (G.feather 1 0 (0.5::Double) == 0.5)
  forM_ [0..100::Int] $ \i -> do
    let z = fromIntegral i/10
        ((x,y,_),_) = G.outline (G.section id p z)
    assert "drawn path is walkable" (G.sample road x z == Just y)
  stripe <- either fail pure (G.profile
    (G.Knot 0 18 0 3.7 :| [G.Knot 33 (-18) 4 3.7] :: NonEmpty (G.Knot Float)))
  forM_ [0..330::Int] $ \i -> do
    let z = fromIntegral i / 10
        ((l,h,_),(r,_,_)) = G.outline (G.section id stripe z)
        height x = G.sample (G.ribbon id stripe) x z
    assert "both Float edges walkable" (height l == Just h && height r == Just h)
    assert "no extra margin" (height (l-0.00001) == Nothing && height (r+0.00001) == Nothing)
