{-# LANGUAGE DataKinds #-}

-- | The same Vulkan scene and passes serve prints and the orbit viewer.
module Ametsuchi.HGIO.Renderer
  ( Style(..), WaterExtent(..), Contact(..), Painter, withPainter, photograph, present
  ) where

import Ametsuchi.HGIO.Scene
import Control.Exception (bracket)
import Data.Maybe (isJust, mapMaybe, maybeToList)
import GameIO.Graphics
import GameIO.Graphics.Compositor qualified as C
import GameIO.Graphics.Geometry qualified as V
import GameIO.Graphics.Lighting qualified as L
import GameIO.Graphics.Program (Mat4Slot, Program, mapInputs, parameterMat4, programDraw, uniformMat4, withProgram)
import GameIO.Graphics.Relief qualified as R
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S

data Style = Daylight | Dusk deriving (Eq, Show)
data WaterExtent = AuthoredWater | SeaHorizon deriving (Eq, Show)
data Contact = Broad | Tight | Off deriving (Eq, Show)

data Painter = Painter
  { compositor :: !C.Compositor
  , geometry :: !(Maybe Mesh)
  , water :: !(Maybe Mesh)
  , paint :: !(Program PaintInput)
  , waterPaint :: !(Program WaterInput)
  , mirror :: !(Maybe (Float, Program PaintInput))
  , sky :: !(Screen Camera)
  , openSea :: !(Maybe (Screen (Camera,Texture)))
  , relief :: !R.Relief
  , display :: !(Screen Texture)
  , source :: !Texture
  , shadowMatrix :: !Mat4
  , radius :: !Float
  , style :: !Style
  , shading :: !Contact
  }

data PaintInput = PaintInput
  { receiver :: !Vec4
  , sunSpace :: !Mat4
  , depthMap :: !Texture
  }

data WaterInput = WaterInput
  { materialInput :: !PaintInput
  , reflectionMap :: !Texture
  , surfaceParameters :: !Vec4
  }

shadowSize :: Int
shadowSize = 2048

sun :: Style -> Vec3
sun Daylight = V.unit (Vec3 (-0.75) 0.53 0.40)
sun Dusk = V.unit (Vec3 (-0.70) 0.28 (-0.66))

sunlight :: Style -> Vec3
sunlight Daylight = Vec3 2.06 1.70 1.16
sunlight Dusk = Vec3 2.68 1.25 0.52

horizon, zenith :: Style -> Vec3
horizon Daylight = Vec3 0.40 0.54 0.61
horizon Dusk = Vec3 0.80 0.42 0.24
zenith Daylight = Vec3 0.039 0.144 0.34
zenith Dusk = Vec3 0.049 0.103 0.24

withPainter :: Renderer -> Scene -> Style -> WaterExtent -> Contact -> (Painter -> IO a) -> IO a
withPainter renderer scene look coverage mode use =
  withMesh (opaqueMesh scene) $ \mesh ->
  withMesh (waterMesh scene) $ \liquid ->
    C.withCompositor renderer $ \composition ->
    withScreen renderer (skyBindings look) $ \background ->
    withScreen renderer (finish <$> sampler id) $ \output ->
    withProgram renderer WorldDepth (paintBindings look Nothing) $ \material ->
    withMirror (mesh *> (surfaceY <$> waterLevel scene)) $ \reflection ->
    withSea (isJust reflection) $ \ocean ->
    withProgram renderer WorldDepth (waterBindings look (isJust reflection)) $ \liquidMaterial ->
    R.withReliefMode renderer (if mode == Tight then R.TightContact else R.BroadContact) $ \contact ->
    bracket (createRenderTarget renderer RGBA8 shadowSize shadowSize)
            (destroyRenderTarget renderer) $ \shadow -> do
      light <- projectionFromSun look extent
      -- The light, geometry and shadow attachment are fixed for the viewer.
      let fromLight = [WorldDraw m Nothing light | m <- maybeToList mesh]
          cast = Frame black (mapMaybe shadowCaster fromLight) []
      renderOffscreen renderer [RenderPass shadow cast]
      use (Painter composition mesh liquid material liquidMaterial reflection background ocean contact output
        (renderTargetDepth shadow) light extent look mode)
  where
    extent = sceneRadius scene
    withMesh Nothing action = action Nothing
    withMesh (Just mesh) action =
      bracket (createMesh renderer mesh) (destroyMesh renderer) (action . Just)
    withMirror Nothing action = action Nothing
    withMirror (Just plane) action =
      withProgram renderer WorldDepth (paintBindings look (Just plane)) (\program -> action (Just (plane,program)))
    withSea reflectScene action = case (coverage, waterLevel scene) of
      (SeaHorizon, Just level) ->
        withScreen renderer (oceanBindings look level extent reflectScene) (action . Just)
      _ -> action Nothing

projectionFromSun :: Style -> Float -> IO Mat4
projectionFromSun look extent = do
  view <- projection (lookAtMat4 (V.times (2 * extent) (sun look)) zero yUp)
  lens <- projection (orthographicMat4 (2.22 * extent) 1 (0.25 * extent) (3.25 * extent))
  pure (multiplyMat4 lens view)
  where
    projection = either (fail . show) pure

black :: Color
black = Color 0 0 0 1

data Layer = Reflection | Painted | Contact deriving (Eq, Ord, Show)

picture :: Painter -> (Int,Int) -> (Int,Int) -> Camera -> C.Picture Layer
picture painter dimensions outputSize view =
  C.Picture
    (reflectionLayers ++
      [ C.Layer Painted RGBA16Float targetSize world
      , C.Layer Contact RGBA16Float targetSize (R.relief (relief painter) dimensions look Painted)
      ])
    (screen (display painter) outputSize <$> C.colorOf Contact)
  where
    targetSize = uncurry C.Fixed dimensions
    (width,height) = dimensions
    extent = radius painter
    lit cameraView = PaintInput (v4 (cameraEye cameraView) extent) (shadowMatrix painter) (source painter)
    solids program cameraView =
      [programDraw program mesh (cameraTransform cameraView) (lit cameraView)
      | mesh <- maybeToList (geometry painter)]
    background cameraView size = [screenBatch (sky painter) size cameraView]
    opaque = solids (paint painter) view
    world = case mirror painter of
      Just (plane,_) -> sceneFrame plane <$> C.colorOf Reflection
      Nothing -> pure (sceneFrame 0 (source painter))
    sceneFrame plane texture = FrameWithBackground black (backdrop texture)
      (opaque ++
        [ programDraw (waterPaint painter) mesh (cameraTransform view)
          (WaterInput (lit view) texture (Vec4 (1/fromIntegral width) (1/fromIntegral height) plane 0))
        | mesh <- maybeToList (water painter)]) []
    backdrop texture = case openSea painter of
      Just ocean -> [screenBatch ocean dimensions (view,texture)]
      Nothing -> background view dimensions
    reflectionLayers =
      [ let reflected = reflectCamera plane view
            reflectionSize = ((width+1) `div` 2, (height+1) `div` 2)
            reflectedFrame = FrameWithBackground black (background reflected reflectionSize)
                              (solids material reflected) []
        in C.Layer Reflection RGBA16Float (uncurry C.Fixed reflectionSize) (pure reflectedFrame)
      | (plane, material) <- maybeToList (mirror painter)
      ]
    look = (R.daylight (cameraNear view) (cameraFar view) (cameraFov view))
      { R.contactRadius = max (extent * 0.009) (min 1.25 (extent * 0.038))
      , R.contactStrength = if shading painter == Off then 0 else 0.64
      , R.hazeStart = V.norm (cameraEye view) - extent * 0.58
      , R.hazeDensity = 0.12 / extent
      , R.hazeColor = case style painter of
          Daylight -> Vec3 0.43 0.55 0.63
          Dusk -> Vec3 0.36 0.28 0.35
      , R.shaftStrength = 0
      }

-- Reflection is a planar mirror in world space. Transform both the view's
-- position and basis so the sky in the reflected image travels with it.
reflectCamera :: Float -> Camera -> Camera
reflectCamera plane view = view
  { cameraEye = flipYPoint (cameraEye view)
  , cameraForward = flipY (cameraForward view)
  , cameraRight = flipY (cameraRight view)
  , cameraUp = flipY (cameraUp view)
  , cameraTransform = multiplyMat4 (cameraTransform view) mirrorY
  }
  where
    flipY (Vec3 x y z) = Vec3 x (-y) z
    flipYPoint point = V.plus shift (flipY point)
    shift = Vec3 0 (2 * plane) 0
    mirrorY = multiplyMat4 (translateMat4 shift) (scaleMat4 (Vec3 1 (-1) 1))

photograph :: Painter -> (Int,Int) -> Camera -> IO FramePixels
photograph painter size@(w,h) view = C.photograph (compositor painter) size
  (picture painter renderSize size view)
  where
    renderSize
      | max w h <= 1920 = (w * 2, h * 2)
      | otherwise = size

present :: Painter -> (Int,Int) -> Camera -> IO FrameStatus
present painter size view = C.present (compositor painter) size (picture painter size size view)

data RaySlots = RaySlots !UniformSlot !UniformSlot !UniformSlot

rayBindings :: Bindings Camera RaySlots
rayBindings = RaySlots
  <$> parameter (flip v4 0 . cameraForward)
  <*> parameter (flip v4 0 . cameraRight)
  <*> parameter (flip v4 0 . cameraUp)

skyBindings :: Style -> Bindings Camera FragmentShader
skyBindings look = skyFragment look <$> rayBindings

skyFragment :: Style -> RaySlots -> FragmentShader
skyFragment look slots = FragmentShader (S.rgba (skyRadiance look (cameraRay slots)) 1)

cameraRay :: RaySlots -> S.F l Vec3
cameraRay (RaySlots forward right up) =
  let uv = InterpolatedUV * 2 - 1
  in S.unit (S.xyz (Uniform forward) + S.scale (S.x uv) (S.xyz (Uniform right))
                                    - S.scale (S.y uv) (S.xyz (Uniform up)))

skyRadiance :: Style -> S.F l Vec3 -> S.F l Vec3
skyRadiance look ray =
  let altitude = S.y ray
      drift = S.v2 (S.x ray) (S.z ray) / S.splat (0.16 + 1.07 * S.maxE 0 altitude)
      density = 0.62 * S.noise2 (drift * S.v2 2.9 6.5)
              + 0.24 * S.noise2 (drift * S.v2 6.0 15.1 + 7.4)
              + 0.14 * S.noise2 (drift * S.v2 12.0 29.7 + 16.0)
      cloud = S.smoothstep 0.52 0.84 density * S.smoothstep 0.008 0.14 altitude
      above = S.dot ray (constant3 (sun look))
      daylight = S.scale (0.16 + 0.56 * S.saturate above) (constant3 (horizon look))
      disc = 6 * S.smoothstep 0.99948 0.99964 above
  in skyColour look ray + S.scale cloud daylight + S.scale disc (constant3 (sunlight look))

oceanBindings :: Style -> WaterLevel -> Float -> Bool -> Bindings (Camera,Texture) FragmentShader
oceanBindings look level extent reflectScene =
  oceanFragment look level extent <$> mapInputs fst rayBindings
    <*> parameter (flip v4 0 . cameraEye . fst) <*> reflected
  where
    reflected = if reflectScene then Just <$> sampler snd else pure Nothing

oceanFragment :: Style -> WaterLevel -> Float -> RaySlots -> UniformSlot -> Maybe TextureSlot -> FragmentShader
oceanFragment look level extent slots eyeSlot reflected = FragmentShader $
  let ray = cameraRay slots
      eye = S.xyz (Uniform eyeSlot)
      altitude = S.y ray
      aboveWater = S.y eye - FloatLiteral (surfaceY level)
      hits = BoolBinary Both (Compare Greater aboveWater 0) (Compare Less altitude 0)
      heavens = skyRadiance look ray
      sea = let distance = aboveWater / S.maxE 1e-6 (-altitude)
                limit = FloatLiteral extent
                p = eye + S.scale (S.minE distance (24 * limit)) ray
                sample = mirrorSample reflected InterpolatedUV 1
                tint = constant3 (surfaceColour level)
                ocean = waterRadiance look p (constant3 yUp) (-ray) tint 1 sample
                aerial = S.smoothstep (2.8 * limit) (16 * limit) distance
            in S.mix ocean heavens aerial
  in S.rgba (S.branch hits sea heavens) 1

skyColour :: Style -> S.F l Vec3 -> S.F l Vec3
skyColour look ray =
  let altitude = S.y ray
      above = S.saturate (S.dot ray (constant3 (sun look)))
      skyward = S.smoothstep (-0.038) 0.49 altitude
      colour = S.mix (constant3 (horizon look)) (constant3 (zenith look)) skyward
      veil = (0.24 * above ** 14 + 0.14 * above ** 3) * (1 - 0.55 * skyward)
      below = S.smoothstep 0 0.58 (-altitude)
  in S.mix colour (constant3 (zenith look) * 0.42) below
     + S.scale veil (constant3 (sunlight look))

paintBindings :: Style -> Maybe Float -> Bindings PaintInput (VertexShader,FragmentShader)
paintBindings look below = (,) defaultVertexShader <$>
  (paintFragment look below <$> parameter receiver <*> parameterMat4 sunSpace <*> sampler depthMap)

paintFragment :: Style -> Maybe Float -> UniformSlot -> Mat4Slot -> TextureSlot -> FragmentShader
paintFragment look below location matrix shadow = case below of
  Nothing -> FragmentShader colour
  Just elevation -> MaskedFragmentShader
    (Compare Less (S.y InterpolatedPosition) (FloatLiteral elevation)) colour
  where
    colour :: S.F l Vec4
    colour =
      let S.Geometry p n v = geometryAt location
          (_, direct) = illumination look location matrix shadow p n
          albedo = S.xyz InterpolatedColor
          matte = matteSurface look p n v albedo direct
          emission = S.scale (2.5 * S.x InterpolatedExtra) albedo
      in S.rgba (matte + emission) 1

waterBindings :: Style -> Bool -> Bindings WaterInput (VertexShader,FragmentShader)
waterBindings look hasReflection = (,) defaultVertexShader <$>
  (waterFragment look <$> mapInputs materialInput (parameter receiver)
                      <*> mapInputs materialInput (parameterMat4 sunSpace)
                      <*> mapInputs materialInput (sampler depthMap)
                      <*> parameter surfaceParameters <*> reflected)
  where
    reflected = if hasReflection then Just <$> sampler reflectionMap else pure Nothing

geometryAt :: UniformSlot -> S.Geometry l
geometryAt location = S.Geometry p n v
  where
    p = InterpolatedPosition
    v = S.unit (S.xyz (Uniform location) - p)
    faceNormal = S.unit InterpolatedNormal
    n = S.choose (Compare Less (S.dot faceNormal v) 0) (-faceNormal) faceNormal

illumination :: Style -> UniformSlot -> Mat4Slot -> TextureSlot -> S.F l Vec3 -> S.F l Vec3
             -> (S.F l Float, S.F l Vec3)
illumination look location matrix shadow p n = (visibility, direct)
  where
    lambert = S.saturate (S.dot n (constant3 (sun look)))
    texel = 1 / fromIntegral shadowSize
    normalBias = S.w (Uniform location) * texel * (1.2 - 0.65 * lambert)
    clip = MatrixVector (uniformMat4 matrix) (S.rgba (p + S.scale normalBias n) 1)
    visibility = L.pcf3x3 shadow (S.splat (1.4 * texel)) 0.00029 clip
    direct = S.scale (lambert * (0.04 + 0.96 * visibility)) (constant3 (sunlight look))

matteSurface :: Style -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3
             -> S.F l Vec3 -> S.F l Vec3
matteSurface look p n v albedo direct =
  let uv = S.v2 (S.x p + 0.47 * S.z p) (S.y p + 0.37 * S.z p)
      coarse = S.noise2 (uv * 1.65)
      fine = S.noise2 (uv * 16)
      grit = 0.88 + 0.15 * coarse + 0.15 * fine
      faceUp = S.saturate (S.y n * 0.52 + 0.48)
      hemisphere = case look of
        Daylight -> S.mix (S.v3 0.23 0.21 0.22) (S.v3 0.36 0.44 0.62) faceUp
        Dusk -> S.mix (S.v3 0.17 0.12 0.14) (S.v3 0.27 0.34 0.59) faceUp
      edge = S.fresnel 0.01 (S.dot n v) * (0.29 * faceUp + 0.04)
      halfAngle = S.unit (v + constant3 (sun look))
      lobe = S.saturate (S.dot halfAngle n) ** 30
      highlight = S.scale (lobe * (0.025 + 0.02 * fine)) direct
  in albedo * S.scale grit (hemisphere + direct)
     + S.scale edge (hemisphere * (0.15 + 0.6 * albedo)) + highlight

waterFragment :: Style -> UniformSlot -> Mat4Slot -> TextureSlot -> UniformSlot -> Maybe TextureSlot
              -> FragmentShader
waterFragment look location matrix shadow grid reflected = FragmentShader $
  let S.Geometry p n v = geometryAt location
      (visibility, direct) = illumination look location matrix shadow p n
      albedo = S.xyz InterpolatedColor
      params = Uniform grid
      exactPlane = 1 - S.smoothstep 0.012 0.04 (abs (S.y p - S.z params))
      screenUV = S.xy FragmentCoordinates * S.xy params
      sample = mirrorSample reflected screenUV exactPlane
      liquid = waterRadiance look p n v albedo visibility sample
  in S.rgba (S.branch (Compare Greater (S.y n) 0.60) liquid (matteSurface look p n v albedo direct)) 1

mirrorSample :: Maybe TextureSlot -> S.F l Vec2 -> S.F l Float -> S.F l Vec2 -> S.F l Vec3 -> S.F l Vec3
mirrorSample reflected uv planeWeight offset angularSky = case reflected of
  Nothing -> angularSky
  Just slot ->
    let sampleUV = uv + offset
        edge = S.maxE (abs (S.x sampleUV - 0.5)) (abs (S.y sampleUV - 0.5))
        weight = planeWeight * (1 - S.smoothstep 0.475 0.5 edge)
    in S.mix angularSky (S.xyz (SampleAt slot sampleUV)) weight

waterRadiance :: Style -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3 -> S.F l Float
              -> (S.F l Vec2 -> S.F l Vec3 -> S.F l Vec3) -> S.F l Vec3
waterRadiance look p n v albedo visibility reflected =
  let uv = S.v2 (S.x p) (S.z p)
      current = S.noise2 (uv * S.v2 0.19 0.43)
      tide = S.noise2 (uv * S.v2 0.31 0.17 + 6)
      flow = S.x uv * 0.37 + S.y uv * 0.94
      crossWave = S.x uv * 0.92 - S.y uv * 0.37
      roll = (S.noise2 (S.v2 (0.7 * crossWave + current) (4.65 * flow + 6 * tide)) - 0.5)
      ripple = sin (5.2 * flow - 9 * tide) * (0.24 + current) +
        0.37 * sin (14 * flow + 2.1 * crossWave + 8.3 * current)
      tideNormal = S.unit (n + S.v3 (0.048 * roll) 0 (0.018 * ripple))
      reflectedRay = S.reflect (-v) tideNormal
      fresnel = S.fresnel 0.14 (S.dot tideNormal v)
      sparkle = S.saturate (S.dot reflectedRay (constant3 (sun look))) ** 85
      under = S.scale ((0.52 + 0.54 * visibility) * (0.86 + 0.14 * tide)) albedo
      angularSky = skyColour look reflectedRay
      reflection = reflected (S.v2 (0.018 * roll) (0.009 * ripple)) angularSky
      glint = S.scale (2.45 * visibility * sparkle) (constant3 (sunlight look))
  in S.mix under (S.scale (0.83 + 0.17 * visibility) reflection) fresnel + glint

constant3 :: Vec3 -> S.F l Vec3
constant3 (Vec3 x y z) = S.v3 (FloatLiteral x) (FloatLiteral y) (FloatLiteral z)

finish :: TextureSlot -> FragmentShader
finish pixels = FragmentShader $
  let uv = InterpolatedUV
      centre = uv - 0.5
      falloff = 1 - 0.23 * S.smoothstep 0.15 0.53 (S.dot centre centre)
      radiance = S.scale (falloff * 1.12) (S.xyz (SampleAt pixels uv))
      dither = (S.noise2 (S.xy FragmentCoordinates) - 0.5) / 220
  in S.rgba (S.saturate (S.filmic radiance ** (1 / 2.2) + S.splat dither)) 1
