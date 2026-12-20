module PlacementTests (tests) where

import qualified Ametsuchi.Geometry as Geometry
import qualified Ametsuchi.Ground as Ground
import qualified Ametsuchi.Placement as P
import qualified Ametsuchi.Surface as S
import qualified Ametsuchi.Trail as T
import qualified Ametsuchi.Types as W
import Ametsuchi.Compile (compile)
import Ametsuchi.Json (J(..))
import Data.Either (isLeft)
import qualified Tracks
import Control.Monad (forM_, unless)

tests :: IO ()
tests = do
  let check name ok = unless ok (fail name)
      require name = maybe (fail name) pure
      top = S.flat 'c' (0,1,0) (1,0.5) S.Rectangle "oak" :: S.Surface Char Double String
      floor1 = S.flat 'p' (0,0,0) (3,3) S.Rectangle ()
      floor2 = floor1 {S.centreX = 4, S.halfWidth = 0.75}
      nan = 0 / 0
      near x y = abs (x-y) < 1e-8
  b <- require "box" (P.box 1 top)
  b' <- require "move" (P.moveBox (4,1,0) (pi/2) b)
  check "invalid" (P.box 0 top == Nothing && P.moveBox (nan,1,2) 0 b == Nothing &&
                   P.box nan top == Nothing && P.box 1 (top {S.footprint = S.Ellipse}) == Nothing)
  check "original pad only" (P.supportedBy 0 floor1 b && not (P.supportedBy 0 floor2 b))
  check "rotated pad" (P.supportedBy 0 floor2 b' && not (P.supportedBy 0 floor1 b'))
  check "no self support" (not (P.supportedBy 0 (floor1 {S.surfaceKey = 'c'}) b))
  check "corner misses ellipse" (not (P.supportedBy 0
    (floor1 {S.halfWidth=1, S.halfDepth=0.5, S.footprint=S.Ellipse}) b))
  check "gap" (not (P.supportedBy 0.001 (floor1 {S.elevation=0.01}) b))
  check "foot radius" (P.standAt 0.1 0.9 0 b == Just (0.9,1,0) && P.standAt 0.1 0.91 0 b == Nothing)
  check "rotated footprint" (P.standAt 0 4 0.8 b' /= Nothing && P.standAt 0 4.8 0 b' == Nothing)
  let terrain = Ground.highest (Ground.plane 0) . P.boxGround
  check "old location cleared" (Ground.sample (terrain b') 0 0 == Just 0 &&
                                Ground.sample (terrain b') 4 0 == Just 1)
  check "sight opens" (P.boxHit (-2,0.5,0) (2,0.5,0) b == Just 0.25 &&
                      P.boxHit (-2,0.5,0) (2,0.5,0) b' == Nothing)
  check "sight closes" (P.boxHit (4,0.5,-2) (4,0.5,2) b' == Just 0.25)
  check "inside" (P.boxHit (4,1,0) (4,1,0) b' == Just 0)
  check "bad sight" (P.boxHit (4,nan,0) (4,1,0) b' == Nothing)
  stacked <- require "stack" (P.moveBox (0,2,0) 0 b)
  touching <- require "touching" (P.moveBox (2,1,0) 0 b)
  crossing <- require "crossing" (P.moveBox (1.5,1,0) (pi/4) b)
  check "touching vs overlapping" (not (P.overlaps b stacked) && not (P.overlaps b touching) &&
                                  P.overlaps crossing b && P.overlaps b crossing)
  check "no phantom after rotation" (not (P.overlaps b b'))
  c <- require "step" (T.contact 0 top (0.75,1,0.25))
  forM_ [0..48::Int] $ \i -> do
    let a = fromIntegral i * pi/24
    obj <- require "dynamic pose" (P.moveBox (4,2,3) a b)
    let face = P.boxSurface obj
        part = P.boxPart "load" "#cab070" obj
    mark@(x,y,z) <- require "footprint" (T.reproject face c)
    check "same pose everywhere" (P.standAt 0.1 x z obj == Just mark &&
                                 Ground.sample (P.boxGround obj) x z == Just y &&
                                 Geometry.topAt part x z == Just y)
    hit <- require "vertical sight" (P.boxHit (x,y+1,z) (x,y-2,z) obj)
    check "first hit at top" (near hit (1/3))
    check "corners at base" (all (\(_,h,_) -> h == 1) (P.baseCorners obj))
  let make x width = W.Node "block" Nothing (W.Pose (W.V3 x 0 0) 0)
                      (W.Primitive (W.Block (W.V3 width 1 1))) "#deb887" W.Solid []
      build ns = either (fail . show) pure (compile (W.World 1 ns []))
      request t = Obj [("cell",Num 0.2),("recovery",Num 0.1),("at",Num t),("tolerance",Num 0)
                      ,("steps",Arr [Arr [Num 0, Str "r", Str "block", Arr [Num 0.5,Num 1,Num 0],Num 1]])]
      field key (Right (Obj result)) = case lookup "patches" result of
        Just (Arr [Obj patch]) -> lookup key patch
        _ -> Nothing
      field _ _ = Nothing
  start <- build [make 0 2]
  moved <- build [make 1 2]
  small <- build [make 1 0.5]
  gone <- build []
  let report p = Tracks.run start p (request 5)
  check "report moves contact" (field "position" (report moved) == Just (Arr [Num 1.5,Num 1,Num 0]))
  check "report ages contact" (field "wear" (report moved) == Just (Num 0.5))
  check "missing vs changed" (field "reason" (report gone) == Just (Str "missing-solid-block") &&
                              field "reason" (report small) == Just (Str "outside-top"))
  check "invalid clock and stale contact" (isLeft (Tracks.run start moved (request (-1))) &&
                                            isLeft (Tracks.run gone start (request 0)))
