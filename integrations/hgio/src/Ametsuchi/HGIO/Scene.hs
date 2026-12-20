-- | The compiled scene, in a local frame suitable for float GPU coordinates.
module Ametsuchi.HGIO.Scene
  ( Scene, prepareScene, opaqueMesh, waterMesh, waterLevel, sceneRadius, sceneFromWorld
  , WaterLevel(..)
  , Camera(..), camera, fitEye
  , Orbit, defaultOrbit, moveOrbit, zoomOrbit, orbitEye
  , v4, yUp, zero
  ) where

import Ametsuchi.Geometry qualified as World
import Ametsuchi.Types qualified as World
import Data.Foldable qualified as F
import Data.List (partition)
import GameIO.Graphics.Geometry qualified as V
import GameIO.Graphics.Plan

data Scene = Scene
  { opaqueMesh :: !(Maybe MeshData)
  , waterMesh :: !(Maybe MeshData)
  , waterLevel :: !(Maybe WaterLevel)
  , sceneOrigin :: !World.V3
  , sceneHalfExtent :: !Vec3
  , sceneRadius :: !Float
  }

data WaterLevel = WaterLevel
  { surfaceY :: !Float
  , surfaceColour :: !Vec3
  }

prepareScene :: [World.Part] -> Either String Scene
prepareScene parts = do
  opaque <- mesh solids
  liquid <- mesh water
  pure (Scene opaque liquid mirror origin half (max 0.0001 (V.norm half)))
  where
    visible = filter ((/= World.Trigger) . World.purpose) parts
    (water, solids) = partition (elem "water" . World.labels) visible
    (origin, half) = case visible of
      [] -> (World.V3 0 0 0, Vec3 1 1 1)
      first : rest ->
        let World.Bounds lo hi = F.foldl' enclosing (World.bounds first) (map World.bounds rest)
            delta = World.scale 0.5 (World.minus hi lo)
        in (World.plus lo delta, asVec3 delta)
    -- The largest water slab sets the reflection plane. Other water levels
    -- can still reflect the sky using their individual surface normals.
    mirror = case slabs of
      [] -> Nothing
      first : rest -> Just (snd (F.foldl' larger first rest))
    slabs =
      [ (w*d, WaterLevel (realToFrac (top-centre)) (Vec3 r g b))
      | part <- water
      , World.Block (World.V3 w _ d) <- [World.shape part]
      , let World.Bounds _ (World.V3 _ top _) = World.bounds part
      , let World.V3 _ centre _ = origin
      , let Color r g b _ = linearColour (World.paint part)
      ]
    larger a b = if fst a < fst b then b else a
    mesh group = case concatMap (partVertices origin) group of
      [] -> pure Nothing
      vertices -> Just <$> either (Left . show) Right
        (meshData vertices (take (length vertices) [0..]))

enclosing :: World.Bounds -> World.Bounds -> World.Bounds
enclosing (World.Bounds (World.V3 ax ay az) (World.V3 bx by bz))
          (World.Bounds (World.V3 cx cy cz) (World.V3 dx dy dz)) =
  World.Bounds (World.V3 (min ax cx) (min ay cy) (min az cz))
               (World.V3 (max bx dx) (max by dy) (max bz dz))

partVertices :: World.V3 -> World.Part -> [Vertex]
partVertices origin part = concatMap surface (World.triangles 20 part)
  where
    pigment = linearColour (World.paint part)
    World.Pose base _ = World.pose part
    hint = if "emissive" `elem` World.labels part then 1 else 0

    surface (a,b,c) = map vertex [a,b,c]
      where
        local p = asVec3 (World.minus p a)
        flat@(Vec3 _ ny _) = V.unit (V.cross (local b) (local c))
        normal p = case World.shape part of
          World.Ball radius ->
            V.unit (asVec3 (World.minus p (World.plus base (World.V3 0 radius 0))))
          World.Cylinder _ _ | abs ny < 0.5 ->
            let World.V3 x _ z = World.minus p base
            in V.unit (asVec3 (World.V3 x 0 z))
          _ -> flat
        vertex p = VertexWithDetails (asVec3 (World.minus p origin)) (Vec2 0 0)
                     pigment (normal p) (Vec2 hint 0)

linearColour :: World.Colour -> Color
linearColour source = case source of
  ['#', r, r', g, g', b, b'] -> Color (channel r r') (channel g g') (channel b b') 1
  _ -> Color 0.45 0.45 0.45 1
  where
    channel a b =
      let srgb = fromIntegral (16 * hex a + hex b) / 255
      in if srgb <= 0.04045 then srgb / 12.92 else ((srgb + 0.055) / 1.055) ** 2.4
    hex c
      | '0' <= c && c <= '9' = fromEnum c - fromEnum '0'
      | 'A' <= c && c <= 'F' = fromEnum c - fromEnum 'A' + 10
      | 'a' <= c && c <= 'f' = fromEnum c - fromEnum 'a' + 10
      | otherwise = 0

asVec3 :: World.V3 -> Vec3
asVec3 (World.V3 x y z) = Vec3 (realToFrac x) (realToFrac y) (realToFrac z)

sceneFromWorld :: Scene -> World.V3 -> Vec3
sceneFromWorld scene = asVec3 . flip World.minus (sceneOrigin scene)

data Camera = Camera
  { cameraEye :: !Vec3
  , cameraForward :: !Vec3
  , cameraRight :: !Vec3
  , cameraUp :: !Vec3
  , cameraNear :: !Float
  , cameraFar :: !Float
  , cameraFov :: !Float
  , cameraTransform :: !Mat4
  }

camera :: Scene -> (Int,Int) -> Float -> Vec3 -> Vec3 -> Either String Camera
camera scene (width,height) fov eye target = do
  view <- either (Left . show) Right (lookAtMat4 eye target up)
  lens <- either (Left . show) Right (perspectiveMat4 fov aspect near far)
  pure Camera
    { cameraEye = eye
    , cameraForward = forward
    , cameraRight = V.times (aspect * halfAngle) right
    , cameraUp = V.times halfAngle (V.cross right forward)
    , cameraNear = near
    , cameraFar = far
    , cameraFov = fov
    , cameraTransform = multiplyMat4 lens view
    }
  where
    aspect = fromIntegral width / fromIntegral height
    delta = V.minus target eye
    forward = V.unit delta
    Vec3 x _ z = forward
    up
      | x*x + z*z < 1e-8 = Vec3 0 0 (-1)
      | otherwise = yUp
    right = V.unit (V.cross forward up)
    halfAngle = tan (fov / 2)
    radius = sceneRadius scene
    distance = V.norm delta
    near = max (radius * 0.00001) (min (distance * 0.007) (radius * 0.015))
    far = max (2 * distance) (V.norm eye + 2.3 * radius)

zero, yUp :: Vec3
zero = Vec3 0 0 0
yUp = Vec3 0 1 0

v4 :: Vec3 -> Float -> Vec4
v4 (Vec3 x y z) = Vec4 x y z

-- The default frame fits the eight bounds corners for this lens and aspect.
fitEye :: Scene -> (Int,Int) -> Float -> Vec3 -> Float -> Vec3
fitEye scene (width,height) fov backward zoom =
  V.times ((maximum (map distance corners) * 1.12 + sceneRadius scene * 0.035) * zoom)
    backward
  where
    Vec3 w h d = sceneHalfExtent scene
    corners = [Vec3 x y z | x <- [-w,w], y <- [-h,h], z <- [-d,d]]
    right = V.unit (V.cross yUp backward)
    up = V.cross backward right
    tanY = tan (fov / 2)
    tanX = tanY * fromIntegral width / fromIntegral height
    distance corner =
      V.dot backward corner + max (abs (V.dot right corner) / tanX) (abs (V.dot up corner) / tanY)

data Orbit = Orbit !Float !Float !Float deriving (Eq)

defaultOrbit :: Orbit
defaultOrbit = Orbit 0.64 0.39 1

moveOrbit :: Float -> Float -> Orbit -> Orbit
moveOrbit dx dy (Orbit azimuth altitude zoom) =
  Orbit (wrap (azimuth + dx)) (max (-0.25) (min 1.46 (altitude + dy))) zoom
  where
    circle = 2 * pi
    wrap angle = angle - circle * fromIntegral (floor (angle / circle) :: Int)

zoomOrbit :: Float -> Orbit -> Orbit
zoomOrbit step (Orbit azimuth altitude zoom) =
  Orbit azimuth altitude (max 0.16 (min 7 (zoom * exp step)))

orbitEye :: Scene -> (Int,Int) -> Float -> Orbit -> Vec3
orbitEye scene size fov (Orbit azimuth altitude zoom) =
  fitEye scene size fov direction zoom
  where
    direction = Vec3 (cos altitude * sin azimuth) (sin altitude) (cos altitude * cos azimuth)
