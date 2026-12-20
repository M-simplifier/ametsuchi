# Sample terrain, wind, sun and water

`Ametsuchi.Field` samples a scene at an elapsed time in seconds and a world position in metres. Keep a field for as long as its settings apply. Reuse its time-specific sampler for physics, foliage and particles so objects near one another respond to the same wind.

```haskell
import qualified Ametsuchi.Field as Field
import qualified Ametsuchi.Ground as Ground
import Ametsuchi.Types (Pose(..), V3(..))

wind :: Field.Field V3
wind = Field.exampleWind 32

shelteredWind :: Field.Field V3
shelteredWind = Field.buildingLee building wind
  where
    building = Field.Lee
      { Field.leeBuilding = Pose (V3 0 0 0) 0.55
      , Field.leeSize = V3 6 4 8
      , Field.leeReach = 12
      , Field.leeStrength = 0.8
      }

windAtFourSeconds :: V3 -> V3
windAtFourSeconds = Field.sample shelteredWind 4

windBehindBuilding :: V3
windBehindBuilding = windAtFourSeconds (V3 3 1 5)
```

`exampleWind` combines a prevailing wind, drifting eddies and a gust. For seed 32 the wind speed at the origin rises from 4.5 m/s at zero seconds to 10.8 m/s at four seconds and falls to 4.7 m/s at eight seconds. Set a different `Gust` centre time, yaw or dimensions to place a travelling pulse of your own.

In a `Lee`, use the pose and full local size of the building. The shelter follows the sampled heading. It weakens horizontal wind inside a projected wake and preserves vertical velocity. At the point in the example, the speed drops from 9.9 m/s in the open to 2.2 m/s behind the building.

Use `pure` for a uniform field, `static` for a spatial function and `fmap` to scale or reinterpret a result. An expression such as `plus <$> wind <*> extraGust` adds two velocity fields at the same sample coordinates. To make a flow with eddies, use `curlFlow` on a scalar stream function expressed in square metres per second. `advect` moves that function at a velocity in metres per second.

## Shape a hillside

`valueNoise` interpolates a seeded lattice on X/Z. `fractalNoise` adds up to sixteen weighted octaves and normalizes the result to the same range of [-1, 1]. Layer sizes and weights are prepared once for each field. `ridge` folds zero contours into crests and maps the result to [0, 1]. Multiply the resulting values by your relief in metres before using them as elevation.

```haskell
hillside :: Ground.Ground Double
hillside = Ground.ground $ \x z -> Just (heightAt (V3 x 0 z))
  where
    hills = Field.ridge (Field.fractalNoise 81 Field.defaultFractal)
    heightAt = Field.sample ((18 *) <$> hills) 0
```

Each octave uses four lattice corners per sample. A field at the same world coordinates gives the same noise on both sides of a terrain tile boundary. Sample the same field at shared mesh vertices or pass it to `Ground` to combine it with another elevation function.

## Light and animate a pond

```haskell
pond :: Field.Field Field.WaterSample
pond = Field.waterSurface 1.6
  [ Field.Wave 0.22 8 0.35 1.4 0
  , Field.Wave 0.06 2.4 1.7 0.65 0.9
  ]

pondAtFourSeconds :: Field.WaterSample
pondAtFourSeconds = Field.sample pond 4 (V3 2 0 3)

lightAtFourSeconds :: V3
lightAtFourSeconds = Field.sunDirection Field.defaultDayCycle 4
```

`waterHeight` is the world-space Y including the mean level. `waterNormal` points up from the inclined surface. `waterVerticalSpeed` is the rate of change in height at a fixed X/Z position. Both derivatives come from the same wave phases used for the height. The sum is a height surface suitable for shading and buoyancy cues.

`sunDirection` points towards the sun. Its Y component crosses the horizon as the day repeats. With the default 120-second cycle, sunrise is at zero, noon at 30 and sunset at 60. Set `noonYaw` to turn the whole orbit around Y and `noonElevation` to adjust its tilt.
