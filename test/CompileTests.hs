module CompileTests (tests) where

import Ametsuchi.Compile
import Ametsuchi.Types
import Ametsuchi.Codec (worldJson, parseWorld)
import Ametsuchi.Geometry (topAt)
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.List (sort)

tests :: IO ()
tests = do
  let check label value = unless value (fail label)
      must = either (fail . show) pure
      bare k p f = Node k p identity f "#afafaf" Solid []
      house = bare "inn" Nothing (House (V3 4 5 4) 2)
      post = bare "post" (Just "inn/roof") (Primitive (Cylinder 0.1 3))
      flag = (bare "flag" (Just "post") (Primitive (Block (V3 1 1 0.1))))
              { local = Pose (V3 0.5 2 0) 0 }
      hill = bare "hill" Nothing (Terrain (V3 9 3 6) 6)
      lamp = "inn/front/1/left/glass"
      off = Touch lamp (V3 0 0 0) Nothing True
      w = World 19 [flag,post,house,hill] []
      invalid xs = isLeft (compile (World 0 xs []))
  b <- must (compile w)
  check "all nodes expanded" (sort (changedGenerators b) == ["flag","hill","inn","post"])
  check "order independent" (fmap parts (compile w {nodes=reverse (nodes w)}) == Right (parts b))
  check "group cycle" (invalid [bare "a" (Just "b") Group,bare "b" (Just "a") Group])
  check "generated cycle" (invalid [house {parent=Just "post"},post])
  check "duplicate" (invalid [post,post,house])
  check "namespaced id" (invalid [house {nodeId="bad/id"}])
  check "unresolved target" (isLeft (apply b [Retouch off {target="inn/mist"}]))
  check "bad colour" (isLeft (apply b [Repaint "inn" "#zzzzff"]))
  check "bad dimension" (invalid [house {form=Primitive (Ball (0/0))}])
  check "invalid seed" (isLeft (apply b [Reseed minBound]))
  check "invalid absolute" (isLeft (apply b [Move "inn" (Pose (V3 0 0 1e9) (1/0))]))
  check "orphan attachment" (isLeft (apply b [Remove "inn"]))
  check "missing update" (isLeft (apply b [Move "mist" identity]))
  check "cannot remove attached frame" (isLeft (apply b [Retouch off {target="inn/roof"}]))
  without <- must (apply b [Retouch off])
  check "no generator invalidated by local hide"
    (null (changedGenerators without) && part without lamp == Nothing)
  check "named removal" (difference b without == Delta [] [lamp] [])
  let shorten = Put (house {form=House (V3 4 3 4) 1})
  check "regeneration protects work" (isLeft (apply without [shorten]))
  _ <- must (apply without [shorten, Clear lamp])
  restored <- must (apply without [Clear lamp])
  check "reversible retouch" (parts b == parts restored && revision b == revision restored)
  lifted <- must (apply b [Retouch off {target="inn/roof", offset=V3 0 2 0, hidden=False}])
  check "generated parent carries subtree" (sort (changedGenerators lifted) == ["flag","post"])
  let delta = V3 0 2 0
      point x = position <$> absolute x "flag"
  check "generated frame" (point lifted == fmap (plus delta) (point b))
  let end = (bare "end" Nothing Group) {local=Pose (V3 4 1 0) 0}
      home = bare "start" Nothing Group
      bridge = bare "span" Nothing (LinkedBridge (Anchor "start" (V3 0 0 0))
                    (Anchor "end" (V3 0 0 1)) 2)
      lamps = (bare "lamps" (Just "span") (Primitive (Ball 0.2))) {local=Pose (V3 0 3 0) 0}
      linkWorld = World 0 [bridge,lamps,end,home] []
  check "anchors round trip" (parseWorld (worldJson linkWorld) == Right linkWorld)
  link <- must (compile linkWorld)
  check "cycle through linked bridge" (isLeft (apply link [Put end {parent=Just "span/deck"}]))
  check "two coincident anchors" (isLeft (apply link [Move "end" (Pose (V3 0 1 (-1)) 0)]))
  check "avoid meaningless bridge transform" (isLeft (apply link [Move "span" (local end)]))
  check "child attached at origin of deck" (fmap position (absolute link "lamps") == Just (V3 0 3 0))
  forM_ [0..25::Int] $ \i -> do
    let dest = Pose (V3 18 (sin a) 4) a
        a = fromIntegral i * pi/12
        V3 x h z = at dest (V3 0 0 1)
    moved <- must (apply link [Move "end" dest])
    let sampled = part moved "span/deck" >>= \deck -> topAt deck x z
    check "deck joins rotating bank" (maybe False (\y -> abs (y-h) < 1e-10) sampled)
    check "recompile only affected end" ("start" `notElem` changedGenerators moved)
  let red = Repaint "post" "#bb1313"
      blue = Repaint "post" "#1313bb"
  check "conflicting paint" (isLeft (merge b [red] [blue]))
  together <- must (merge b [Retouch off] [red])
  check "commuting paint and hide" (difference b together == Delta [] [lamp] ["post"])
  forM_ [0..25::Int] $ \i -> do
    let yaw' = fromIntegral i/8
        place = Move "inn" (Pose (V3 yaw' 1 2) yaw')
    v <- must (apply together [place])
    fresh <- must (compile (source v))
    check "only dependents" (sort (changedGenerators v) == ["flag","inn","post"])
    check "incremental build matches fresh" (parts v == parts fresh && revision v == revision fresh)
    check "touch survives move" (part v lamp == Nothing)
    check "flag attached to transformed post"
      (absolute v "flag" == fmap (\f -> compose f (local flag)) (absolute v "post"))
