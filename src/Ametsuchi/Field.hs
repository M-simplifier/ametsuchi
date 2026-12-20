-- | Pure fields shared by everything in a scene. Sample with elapsed seconds
-- and a world-space position in metres, with Y up and yaw in radians.
module Ametsuchi.Field
  ( Field(..)
  , static
  , advect
  , valueNoise
  , Fractal(..)
  , defaultFractal
  , fractalNoise
  , ridge
  , curlFlow
  , Gust(..)
  , passingGust
  , Lee(..)
  , buildingLee
  , exampleWind
  , DayCycle(..)
  , defaultDayCycle
  , sunDirection
  , Wave(..)
  , WaterSample(..)
  , waterSurface
  ) where

import Ametsuchi.Types (Pose(..), V3(..), minus, plus, rotate, scale, unplace)
import Data.Bits (shiftR, xor)
import Data.Int (Int64)
import qualified Data.List as List
import Data.Maybe (mapMaybe)
import Data.Word (Word64)

-- | 'fmap' transforms a field's result. Applicative operations evaluate all
-- contributing fields at the same time and position.
newtype Field a = Field { sample :: Double -> V3 -> a }

instance Functor Field where
  fmap f (Field readField) = Field $ \seconds -> f . readField seconds

instance Applicative Field where
  pure value = static (const value)
  Field readFunction <*> Field readArgument = Field $ \seconds ->
    let functionAt = readFunction seconds
        argumentAt = readArgument seconds
    in \point -> functionAt point (argumentAt point)

-- | Lift a time-independent spatial function.
static :: (V3 -> a) -> Field a
static = Field . const

-- | Translate the pattern at a constant velocity in metres per second.
advect :: V3 -> Field a -> Field a
advect velocity (Field readField) = Field $ \seconds ->
  let displacement = scale seconds velocity
      atTime = readField seconds
  in \point -> atTime (minus point displacement)

-- | Seeded value noise on X/Z with quintic interpolation between lattice
-- corners. The result is in [-1, 1]. Cell size is in metres. A nonpositive
-- or non-finite cell size gives a constant zero field. A coordinate whose
-- magnitude reaches 2^52 cells has lost fractional precision and samples zero.
valueNoise :: Int -> Double -> Field Double
valueNoise worldSeed cellSize
  | positive cellSize = static (noiseAt (fromIntegral worldSeed) cellSize)
  | otherwise = pure 0

data Fractal = Fractal
  { fractalCellSize :: !Double   -- ^ Cell size of the broadest octave, in metres.
  , fractalOctaves :: !Int       -- ^ Number of octaves, clamped to [0, 16].
  , fractalLacunarity :: !Double -- ^ Frequency multiplier, at least 1.
  , fractalGain :: !Double       -- ^ Amplitude multiplier, clamped to [0, 1].
  } deriving (Eq, Show)

defaultFractal :: Fractal
defaultFractal = Fractal 48 4 2 0.5

-- | A normalized sum of value noise layers, in [-1, 1]. With one octave
-- this is 'valueNoise' at the base cell size. An empty sum is zero.
fractalNoise :: Int -> Fractal -> Field Double
fractalNoise worldSeed settings = case layers of
  [] -> pure 0
  _ -> static $ \point -> List.foldl' (addOctave point) 0 layers / weightTotal
  where
    count = min 16 (fractalOctaves settings)
    frequencyStep = max 1 (finiteOr 1 (fractalLacunarity settings))
    amplitudeStep = unit (finiteOr 0 (fractalGain settings))
    layers = octaves count (fromIntegral worldSeed) (fractalCellSize settings) 1
    weightTotal = sum [weight | (_, _, weight) <- layers]

    octaves remaining salt cellSize weight
      | remaining <= 0 || not (positive cellSize) || weight == 0 = []
      | otherwise = (salt, cellSize, weight) :
          octaves (remaining - 1) (salt + 0x9e3779b97f4a7c15)
            (cellSize / frequencyStep) (weight * amplitudeStep)

    addOctave point total (salt, cellSize, weight) =
      total + weight * noiseAt salt cellSize point

-- | Fold values around zero, then square the resulting [0, 1] profile.
-- Zero contours become ridgelines and values beyond [-1, 1] become valleys.
ridge :: Field Double -> Field Double
ridge = fmap $ \value ->
  let crest = unit (1 - abs value)
  in crest * crest

-- | Horizontal velocity from the X/Z curl of a scalar stream function.
-- Use square metres per second for the scalar field and metres for the
-- positive central-difference step. A nonpositive or non-finite step is calm.
curlFlow :: Double -> Field Double -> Field V3
curlFlow stepSize (Field stream)
  | not (positive stepSize) = pure (V3 0 0 0)
  | otherwise = Field $ \seconds ->
      let atTime = stream seconds
          derivative point offset =
            (0.5 * (atTime (plus point offset) - atTime (minus point offset))) / stepSize
      in \point -> V3 (derivative point zStep) 0 (- derivative point xStep)
  where
    xStep = V3 stepSize 0 0
    zStep = V3 0 0 stepSize

data Gust = Gust
  { gustCentre :: !V3          -- ^ Centre at the reference time. X/Z only.
  , gustCentreTime :: !Double  -- ^ Reference time in seconds.
  , gustYaw :: !Double         -- ^ Heading measured from +Z towards +X.
  , gustTravelSpeed :: !Double -- ^ Speed of the envelope in metres per second.
  , gustPeakSpeed :: !Double   -- ^ Extra wind speed at the centre in metres per second.
  , gustHalfLength :: !Double  -- ^ Along-wind ellipse radius in metres.
  , gustHalfWidth :: !Double   -- ^ Crosswind ellipse radius in metres.
  } deriving (Eq, Show)

-- | A moving ellipse that adds horizontal wind and fades to zero at its rim.
-- A gust with a nonpositive radius or peak speed contributes zero.
passingGust :: Gust -> Field V3
passingGust gust
  | not (all positive [gustHalfLength gust, gustHalfWidth gust, gustPeakSpeed gust]) =
      pure (V3 0 0 0)
  | otherwise = Field $ \seconds ->
      let travel = gustTravelSpeed gust * (seconds - gustCentreTime gust)
      in \(V3 x _ z) ->
        let dx = x - centreX
            dz = z - centreZ
            along = (dx * headingX + dz * headingZ - travel) / gustHalfLength gust
            cross = (dx * headingZ - dz * headingX) / gustHalfWidth gust
            envelope = fade (1 - along * along - cross * cross)
        in scale (gustPeakSpeed gust * envelope) heading
  where
    V3 centreX _ centreZ = gustCentre gust
    heading@(V3 headingX _ headingZ) = horizontal (gustYaw gust)

data Lee = Lee
  { leeBuilding :: !Pose    -- ^ Base-centred building pose.
  , leeSize :: !V3          -- ^ Full local width, height and depth in metres.
  , leeReach :: !Double     -- ^ Metres beyond the downwind edge of the footprint.
  , leeStrength :: !Double -- ^ Peak fraction of horizontal wind removed, clamped to [0, 1].
  } deriving (Eq, Show)

-- | Attenuate the horizontal component of any wind field in a building's lee.
-- The wake follows the incoming horizontal heading in the building's local
-- frame. It fades sideways, downstream, and over half a height above and
-- below the building. This is an artistic wake envelope.
buildingLee :: Lee -> Field V3 -> Field V3
buildingLee lee incoming
  | not (all positive [width, height, depth, leeReach lee]) || strength == 0 = incoming
  | otherwise = Field $ \seconds ->
      let atTime = sample incoming seconds
      in \point -> attenuate point (atTime point)
  where
    building = leeBuilding lee
    V3 width height depth = leeSize lee
    strength = unit (finiteOr 0 (leeStrength lee))

    attenuate point wind@(V3 vx vy vz)
      | speedScale == 0 = wind
      | otherwise = V3 (vx * retained) vy (vz * retained)
      where
        speedScale = max (abs vx) (abs vz)
        normalizedX = vx / speedScale
        normalizedZ = vz / speedScale
        magnitude = sqrt (normalizedX * normalizedX + normalizedZ * normalizedZ)
        V3 dx _ dz = rotate (-yaw building)
          (V3 (normalizedX / magnitude) 0 (normalizedZ / magnitude))
        V3 x y z = unplace building point
        along = dx * x + dz * z
        cross = dz * x - dx * z
        halfLength = 0.5 * (abs dx * width + abs dz * depth)
        halfWidth = 0.5 * (abs dz * width + abs dx * depth)
        vertical = fade (1 + y / (height / 2)) * fade (1 + (height - y) / (height / 2))
        leading = fade (along / halfLength)
        trailing = fade (1 - (along - halfLength) / leeReach lee)
        sides = fade (1 - abs cross / halfWidth)
        retained = 1 - strength * vertical * leading * trailing * sides

-- | A 4.5 m/s prevailing wind with drifting eddies and a gust that crosses
-- the origin at four seconds. Sample at world positions to drive vegetation,
-- particles or a character from the same pattern.
exampleWind :: Int -> Field V3
exampleWind worldSeed = plus <$> prevailing <*> (plus <$> eddies <*> gust)
  where
    headingYaw = 0.55
    heading = horizontal headingYaw
    prevailing = pure (scale 4.5 heading)
    eddies = curlFlow 0.5 $ fmap (45 *) $
      advect (scale 3 heading) (fractalNoise worldSeed (Fractal 42 2 2 0.55))
    gust = passingGust Gust
      { gustCentre = V3 0 0 0
      , gustCentreTime = 4
      , gustYaw = headingYaw
      , gustTravelSpeed = 5
      , gustPeakSpeed = 6
      , gustHalfLength = 11
      , gustHalfWidth = 18
      }

data DayCycle = DayCycle
  { daySeconds :: !Double    -- ^ Full day length in seconds.
  , noonTime :: !Double      -- ^ Time of one solar noon, in elapsed seconds.
  , noonElevation :: !Double -- ^ Radians above the horizon, clamped to [0, pi/2].
  , noonYaw :: !Double       -- ^ Solar azimuth at noon, from +Z towards +X.
  } deriving (Eq, Show)

-- | A two-minute day with sunrise at zero seconds and noon at thirty.
defaultDayCycle :: DayCycle
defaultDayCycle = DayCycle 120 30 (pi / 3) 0

-- | A unit vector from the world towards the sun on an inclined circle.
-- Sunrise is a quarter period before noon. Positive Y is above the horizon.
-- A nonpositive or non-finite day length freezes the sun at noon.
sunDirection :: DayCycle -> Double -> V3
sunDirection day = \seconds ->
  let angle = 2 * pi * ((noonTime day - seconds) / daySeconds day)
  in if positive (daySeconds day) && finite angle
    then plus (scale (cos angle) noon) (scale (sin angle) sunrise)
    else noon
  where
    azimuth@(V3 dx _ dz) = horizontal (finiteOr 0 (noonYaw day))
    elevation = max 0 (min (pi / 2) (finiteOr 0 (noonElevation day)))
    noon = plus (scale (cos elevation) azimuth) (V3 0 (sin elevation) 0)
    sunrise = V3 dz 0 (-dx)

data Wave = Wave
  { waveAmplitude :: !Double -- ^ Crest height above mean level, in metres.
  , wavelength :: !Double   -- ^ Crest-to-crest distance in metres.
  , waveYaw :: !Double       -- ^ Propagation heading, from +Z towards +X.
  , waveSpeed :: !Double     -- ^ Phase speed in metres per second.
  , wavePhase :: !Double     -- ^ Phase in radians at the origin and time zero.
  } deriving (Eq, Show)

data WaterSample = WaterSample
  { waterHeight :: !Double        -- ^ World-space Y in metres.
  , waterNormal :: !V3            -- ^ Upward unit normal.
  , waterVerticalSpeed :: !Double -- ^ Height change in metres per second at fixed X/Z.
  } deriving (Eq, Show)

-- | Sum travelling sine waves on X/Z. Height, normal and vertical speed
-- share the same phase evaluation for each wave. Waves with a nonpositive
-- wavelength or non-finite coefficients contribute zero.
waterSurface :: Double -> [Wave] -> Field WaterSample
waterSurface meanLevel waves = Field $ \seconds (V3 x _ z) ->
  let Surface height dx dz speed =
        List.foldl' (addWave seconds x z) (Surface meanLevel 0 0 0) components
  in WaterSample height (normalFromSlope dx dz) speed
  where
    components = mapMaybe prepareWave waves

data WaveComponent = WaveComponent !Double !Double !Double !Double !Double
data Surface = Surface !Double !Double !Double !Double

prepareWave :: Wave -> Maybe WaveComponent
prepareWave wave
  | positive (wavelength wave) && all finite [amplitude, kx, kz, omega, phase] =
      Just (WaveComponent amplitude kx kz omega phase)
  | otherwise = Nothing
  where
    amplitude = waveAmplitude wave
    V3 kx _ kz = scale wavenumber (horizontal (waveYaw wave))
    wavenumber = 2 * pi / wavelength wave
    omega = wavenumber * waveSpeed wave
    phase = wavePhase wave

addWave :: Double -> Double -> Double -> Surface -> WaveComponent -> Surface
addWave seconds x z (Surface height dx dz speed) (WaveComponent amplitude kx kz omega phase) =
  let angle = kx * x + kz * z - omega * seconds + phase
      slope = amplitude * cos angle
  in Surface (height + amplitude * sin angle)
    (dx + slope * kx) (dz + slope * kz) (speed - slope * omega)

normalFromSlope :: Double -> Double -> V3
normalFromSlope dx dz = scale (1 / magnitude) (V3 nx ny nz)
  where
    largest = max 1 (max (abs dx) (abs dz))
    nx = -dx / largest
    ny = 1 / largest
    nz = -dz / largest
    magnitude = sqrt (nx * nx + ny * ny + nz * nz)

noiseAt :: Word64 -> Double -> V3 -> Double
noiseAt salt cellSize (V3 x _ z)
  | inLattice gx && inLattice gz =
      blend fz (blend fx (corner ix iz) (corner (ix + 1) iz))
               (blend fx (corner ix (iz + 1)) (corner (ix + 1) (iz + 1)))
  | otherwise = 0
  where
    gx = x / cellSize
    gz = z / cellSize
    ix = floor gx :: Int64
    iz = floor gz :: Int64
    fx = fade (gx - fromIntegral ix)
    fz = fade (gz - fromIntegral iz)
    corner = latticeValue salt
    -- Beyond this magnitude the fractional lattice coordinate loses precision.
    inLattice coordinate = abs coordinate < 4503599627370496

latticeValue :: Word64 -> Int64 -> Int64 -> Double
latticeValue salt x z = fromIntegral (mixed `shiftR` 11) * (2 / 9007199254740992) - 1
  where
    key = salt + 0x9e3779b97f4a7c15
      + fromIntegral x * 0x632be59bd9b4e019 + fromIntegral z * 0x8cb92ba72f3d8dd7
    first = (key `xor` (key `shiftR` 30)) * 0xbf58476d1ce4e5b9
    second = (first `xor` (first `shiftR` 27)) * 0x94d049bb133111eb
    mixed = second `xor` (second `shiftR` 31)

horizontal :: Double -> V3
horizontal bearing = V3 (sin bearing) 0 (cos bearing)

fade :: Double -> Double
fade value = unit (x * x * x * (x * (x * 6 - 15) + 10))
  where
    x = unit value

blend :: Double -> Double -> Double -> Double
blend weight first second = (1 - weight) * first + weight * second

unit :: Double -> Double
unit = max 0 . min 1

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

positive :: Double -> Bool
positive value = value > 0 && not (isInfinite value)

finiteOr :: Double -> Double -> Double
finiteOr fallback value
  | finite value = value
  | otherwise = fallback
