module FieldTests (tests) where

import Ametsuchi.Field
import Ametsuchi.Types (Pose(..), V3(..), at, identity, minus, rotate)
import Control.Monad (unless)

tests :: IO ()
tests = do
  compositionTests
  noiseTests
  windTests
  sunTests
  waterTests

compositionTests :: IO ()
compositionTests = do
  let signal = Field $ \seconds (V3 x _ z) -> seconds + x - z
      weight = Field $ \seconds (V3 x _ _) -> seconds * x
      point = V3 7 3 2
  expect "applicative fields share time and position"
    (sample ((+) <$> signal <*> weight) 2 point == 21)
  expect "advection moves the pattern and preserves its time argument"
    (sample (advect (V3 3 0 0) signal) 2 point == 1)

noiseTests :: IO ()
noiseTests = do
  let seed = 81
      noise = sample (valueNoise seed 10) 0
      other = sample (valueNoise (seed + 1) 10) 0
      points = [V3 (x * 6.7) 0 (z * 3.4) | x <- [-13 .. 13], z <- [-13 .. 13]]
      fractalAt settings = sample (fractalNoise seed settings) 0
      fbm = fractalAt defaultFractal
      single = defaultFractal { fractalCellSize = 10, fractalOctaves = 1 }
      epsilon = 0.001
      seams = [V3 x 0 z | x <- [-10, 0, 10], z <- [-12.7, -0.3, 7.2]]
      smoothAt (V3 x y z) = all ((< 1e-8) . abs)
        [noise (V3 (x - epsilon) y z) - noise (V3 x y z)
        ,noise (V3 (x + epsilon) y z) - noise (V3 x y z)]
  expect "noise and fractal noise are bounded over a signed grid"
    (all (\point -> bounded (noise point) && bounded (fbm point)) points)
  expect "noise varies spatially and with the seed"
    (noise (V3 0 0 0) /= noise (V3 10 0 0) && any (\p -> noise p /= other p) points)
  expect "noise is shared across elevations and times"
    (sample (valueNoise seed 10) (-1) (V3 (-3) 17 8) == noise (V3 (-3) 0 8))
  expect "negative and positive lattice seams are smooth" (all smoothAt seams)
  expect "one octave and zero gain are the original noise"
    (all (\p -> noise p == fractalAt single p
          && noise p == fractalAt (single { fractalOctaves = 5, fractalGain = 0 }) p) points)
  expect "multiple octaves add variation"
    (any (\p -> abs (fbm p - fractalAt (defaultFractal { fractalOctaves = 1 }) p) > 0.05) points)
  expect "zero octaves and invalid cell size are neutral"
    (fractalAt (single { fractalOctaves = 0 }) (V3 5 0 0) == 0
      && sample (valueNoise seed 0) 0 (V3 5 0 0) == 0)
  let crests = sample (ridge (static (\(V3 x _ _) -> x))) 0
  expect "ridge peaks on zero contours and folds both signs"
    (map (\x -> crests (V3 x 0 0)) [-2, -0.5, 0, 0.5, 2] == [0, 0.25, 1, 0.25, 0])
  where
    bounded value = abs value <= 1 + 1e-12

windTests :: IO ()
windTests = do
  let stream = Field $ \seconds (V3 x _ z) -> x * x * z + 3 * z + seconds
  expect "stream function follows the X/Z curl convention"
    (nearV (sample (curlFlow 0.25 stream) 2 (V3 2 3 3)) (V3 7 0 (-12)))
  let gust = Gust (V3 2 0 3) 5 (pi / 2) 4 7 2 1
      pulse = sample (passingGust gust)
      still = V3 0 0 0
  expect "gust peak arrives at a moving centre"
    (nearV (pulse 5 (V3 2 4 3)) (V3 7 0 0)
      && nearV (pulse 6 (V3 6 0 3)) (V3 7 0 0))
  expect "gust is calm outside its longitudinal and transverse radii"
    (nearV (pulse 6 (V3 2 0 3)) still && nearV (pulse 5 (V3 2 0 4)) still)
  let lee = Lee identity (V3 4 3 6) 8 0.75
      incoming = V3 0 2 8
      wind = sample (buildingLee lee (pure incoming)) 0
      rearEdge = V3 0 1 3
      pose = Pose (V3 10 3 (-6)) 1.1
      rotatedWind = buildingLee (lee { leeBuilding = pose }) (pure (rotate 1.1 incoming))
      reversing = Field $ \seconds -> const (V3 0 2 (8 * cos (pi * seconds)))
      changingWake = sample (buildingLee lee reversing)
  expect "lee reduces the horizontal component at the downwind edge"
    (nearV (wind rearEdge) (V3 0 2 2))
  expect "lee is local in all dimensions"
    (all (nearV incoming . wind) [V3 0 1 (-4), V3 0 1 11, V3 2 1 3, V3 0 5 3])
  expect "lee respects translated and rotated building poses"
    (nearV (sample rotatedWind 0 (at pose rearEdge)) (rotate 1.1 (wind rearEdge)))
  expect "the wake follows the local wind when it reverses"
    (nearV (changingWake 1 rearEdge) (V3 0 2 (-8))
      && nearV (changingWake 1 (V3 0 1 (-3))) (V3 0 2 (-2)))
  let demo = sample (exampleWind 32)
      centre = V3 0 0 0
  expect "the example has a passing gust and shared spatial variation"
    (magnitude (demo 4 centre) > magnitude (demo 0 centre) + 3
      && magnitude (demo 4 centre) > magnitude (demo 8 centre) + 3
      && magnitude (minus (demo 4 centre) (demo 4 (V3 0.25 0 0))) < 0.2
      && magnitude (minus (demo 2 centre) (demo 2 (V3 10 0 6))) > 0.1)

sunTests :: IO ()
sunTests = do
  let sun = sunDirection defaultDayCycle
      V3 _ high _ = sun 30
      V3 _ low _ = sun 90
  expect "sun travels east horizon, noon, west horizon, night"
    (nearV (sun 0) (V3 1 0 0) && high > 0.8
      && nearV (sun 60) (V3 (-1) 0 0) && low < (-0.8))
  expect "sun direction is unit length and repeats over signed days"
    (all (near 1e-9 1 . magnitude . sun) [0, 4 .. 120]
      && nearV (sun (-78)) (sun 42) && nearV (sun 162) (sun 42))
  expect "noon yaw rotates the sun's bearing"
    (nearV (sunDirection (defaultDayCycle { noonYaw = pi / 2 }) 0) (V3 0 0 (-1)))

waterTests :: IO ()
waterTests = do
  let one = sample (waterSurface 5 [Wave 2 8 0 1 0])
  expect "wave heights and crest travel match metre and second units"
    (near 1e-9 7 (waterHeight (one 0 (V3 0 0 2)))
      && near 1e-9 3 (waterHeight (one 0 (V3 0 0 6)))
      && near 1e-9 7 (waterHeight (one 2 (V3 0 30 4))))
  expect "empty waves leave a level surface"
    (sample (waterSurface 5 [Wave 1 0 0 1 0]) 42 (V3 6 3 9)
      == WaterSample 5 (V3 0 1 0) 0)
  let surface = sample (waterSurface 1 [Wave 0.9 7 0.4 1.4 0.3, Wave 0.3 2.8 1.8 (-1) 0])
      seconds = 1.7
      point = V3 2 5 (-4)
      result = surface seconds point
      V3 nx ny nz = waterNormal result
      epsilon = 1e-5
      dx = difference (\x -> waterHeight (surface seconds (V3 x 5 (-4)))) 2 epsilon
      dz = difference (waterHeight . surface seconds . V3 2 5) (-4) epsilon
      dt = difference (\t -> waterHeight (surface t point)) seconds epsilon
  expect "combined waves give the upward unit normal of their height field"
    (ny > 0 && near 1e-9 1 (magnitude (waterNormal result))
      && near 1e-8 0 (nx + ny * dx) && near 1e-8 0 (nz + ny * dz))
  expect "vertical water speed agrees with the height change"
    (near 1e-8 dt (waterVerticalSpeed result))

difference :: (Double -> Double) -> Double -> Double -> Double
difference f centre epsilon = (f (centre + epsilon) - f (centre - epsilon)) / (2 * epsilon)

magnitude :: V3 -> Double
magnitude (V3 x y z) = sqrt (x * x + y * y + z * z)

nearV :: V3 -> V3 -> Bool
nearV a b = magnitude (minus a b) <= 1e-9

near :: Double -> Double -> Double -> Bool
near tolerance a b = abs (a - b) <= tolerance

expect :: String -> Bool -> IO ()
expect label condition = unless condition (fail label)
