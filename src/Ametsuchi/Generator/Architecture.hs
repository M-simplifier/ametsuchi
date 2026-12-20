module Ametsuchi.Generator.Architecture (house, street) where

import Ametsuchi.Generator.Common
import Ametsuchi.Types

data HouseStyle = Cottage | Townhouse | Shopfront

data Palette = Palette
  { roofTiles :: !Colour
  , woodwork :: !Colour
  , shutters :: !Colour
  , stonework :: !Colour
  }

house :: Site -> V3 -> Int -> [Part]
house site = buildHouse site (styles (sample site "style"))
  where
    styles choice
      | choice < 0.33 = Cottage
      | choice < 0.67 = Townhouse
      | otherwise = Shopfront

street :: Site -> Int -> Double -> [Part]
street root count pitch = concatMap plot [0 .. count - 1]
  where
    site = mark "street" root
    phase = floor (4 * sample site "mix") :: Int
    plot index = buildHouse houseSite style (V3 width height depth) floors
      where
        (style, floors, swatch) = case (index + phase) `mod` 4 of
          0 -> (Cottage, 1, "#d5a777")
          1 -> (Townhouse, 2, "#b86c58")
          2 -> (Shopfront, 2, "#708b93")
          _ -> (Townhouse, 3, "#d5c394")
        address = "house/" ++ show index
        plotOrigin = branch site address (upright (fromIntegral index * pitch) 0 0)
        setback = pitch * between plotOrigin "setback" (-0.065) 0.065
        plotSite = shift plotOrigin (upright 0 0 setback)
        houseSite = recolour plotSite (blend 0.44 (material site) swatch)
        width = min 14 (pitch * between plotSite "width" 0.60 0.79)
        depth = min 17 (pitch * between plotSite "depth" 0.78 0.99)
        levelHeight = min 3.35 (pitch * between plotSite "storey-height" 0.42 0.51)
        height = fromIntegral floors * levelHeight

buildHouse :: Site -> HouseStyle -> V3 -> Int -> [Part]
buildHouse root style extent@(V3 width height depth) floors = shell ++ entry ++ windows ++ courses
  where
    site = mark "house" root
    body = material site
    palette = housePalette style body
    levelHeight = height / fromIntegral floors
    skin = min 0.095 (0.025 * min width (min depth levelHeight))
    overhang = min (0.08 * min width depth) (0.23 * levelHeight)
    roofWidth = width + 2 * overhang
    roofDepth = depth + 2 * overhang
    roofFactor = case style of
      Cottage -> 0.45
      Townhouse -> 0.34
      Shopfront -> 0.27
    roofRise = min (height * 0.95) (roofFactor * depth * between site "roof-rise" 0.86 1.16)
    roofSize = V3 roofWidth roofRise roofDepth
    eavesHeight = min (0.14 * levelHeight) (3 * skin)
    roofBase = upright 0 height 0
    shell =
      [ structure site "walls" "wall" identity (Block extent) body
      , structure site "roof" "roof" roofBase (Roof roofSize) (roofTiles palette)
      , ornament site "eaves" "trim" (upright 0 (height - eavesHeight) 0)
          (Block (V3 roofWidth eavesHeight roofDepth)) (woodwork palette)
      , ornament site "ridge" "trim" (upright 0 (height + roofRise - skin / 3) 0)
          (Block (V3 (roofWidth * 0.98) skin (2 * skin))) (shade 0.11 (roofTiles palette))
      , ornament site "plinth" "foundation" identity
          (Block (V3 (width + skin) (0.11 * levelHeight) (depth + skin))) (stonework palette)
      ] ++ chimney (mark "chimney" site) palette roofSize height levelHeight skin

    front = upright 0 0 (depth / 2)
    entrySite = mark "front" (shift site front)
    entry = doorway entrySite style palette width levelHeight skin
    facades =
      [ ("front", front, width, [-0.30, 0.30])
      , ("back", Pose (V3 0 0 (-depth / 2)) pi, width, [-0.30, 0.30])
      , ("right", Pose (V3 (width / 2) 0 0) (pi / 2), depth, [-0.22, 0.22])
      , ("left", Pose (V3 (-width / 2) 0 0) (-pi / 2), depth, [-0.22, 0.22])
      ]
    windows = concat
      [ window windowSite palette wallWidth levelHeight skin
      | (side, facePose, wallWidth, slots) <- facades
      , let faceSite = mark side (branch site side facePose)
      , index <- [0 .. floors - 1]
      , (slot, fraction) <- zip ["left", "right"] slots
      , let windowBase = upright (fraction * wallWidth) ((fromIntegral index + 0.26) * levelHeight) 0
            windowSite = mark "window" (branch faceSite (show index ++ "/" ++ slot) windowBase)
      ]
    courses =
      [ ornament site ("course/" ++ show index) "trim"
          (upright 0 (fromIntegral index * levelHeight - skin) 0)
          (Block (V3 (width + skin) (2 * skin) (depth + skin))) (stonework palette)
      | index <- [1 .. floors - 1]
      ]

housePalette :: HouseStyle -> Colour -> Palette
housePalette style body = Palette
  { roofTiles = blend 0.76 body tile
  , woodwork = blend 0.73 body timber
  , shutters = blend 0.71 body shutter
  , stonework = blend 0.67 body stone
  }
  where
    (tile, timber, shutter, stone) = case style of
      Cottage -> ("#99533d", "#554237", "#496a53", "#aaa28b")
      Townhouse -> ("#474d61", "#443845", "#733f4b", "#c7b79f")
      Shopfront -> ("#535250", "#30484d", "#386d76", "#aab9b6")

chimney :: Site -> Palette -> V3 -> Double -> Double -> Double -> [Part]
chimney site palette (V3 roofWidth roofRise roofDepth) wallHeight levelHeight skin =
  [ ornament site "chimney" "chimney" (upright x start z) (Block chimneySize) brick
  , ornament site "chimney/collar" "trim" (upright x (end - 4 * skin) z)
      (Block (V3 (shaftWidth + skin) skin (shaftDepth + skin))) (shade (-0.17) brick)
  , ornament site "chimney/cap" "trim" (upright x end z)
      (Block (V3 (shaftWidth + 2 * skin) (1.6 * skin) (shaftDepth + 2 * skin))) (woodwork palette)
  ]
  where
    x = roofWidth * between site "chimney-x" (-0.30) 0.30
    z = 0.16 * roofDepth
    start = wallHeight + roofRise * 0.50
    end = wallHeight + roofRise + min (0.31 * levelHeight) (0.16 * roofDepth)
    shaftWidth = min (0.14 * roofWidth) (0.25 * levelHeight)
    shaftDepth = min (0.13 * roofDepth) (0.24 * levelHeight)
    chimneySize = V3 shaftWidth (end - start) shaftDepth
    brick = blend 0.58 (roofTiles palette) "#a46d55"

doorway :: Site -> HouseStyle -> Palette -> Double -> Double -> Double -> [Part]
doorway root style palette facadeWidth levelHeight skin =
  [ timber "door/frame" (upright 0 step 0)
      (Block (V3 (doorWidth + 2 * skin) (doorHeight + skin) skin)) (woodwork palette)
  , timber "door" (upright 0 step skin)
      (Block (V3 doorWidth doorHeight skin)) (shade 0.21 (shutters palette))
  , timber "door/panel" (upright 0 (step + 0.11 * doorHeight) (2 * skin))
      (Block (V3 (0.80 * doorWidth) (0.40 * doorHeight) (skin / 3))) (shutters palette)
  , timber "door/transom" (upright 0 (step + 0.70 * doorHeight) (2 * skin))
      (Block (V3 (0.77 * doorWidth) (0.21 * doorHeight) (skin / 3))) "#587986"
  , timber "door/handle" (upright (0.34 * doorWidth) (step + 0.44 * doorHeight) (2.4 * skin))
      (Block (V3 (1.3 * skin) (1.1 * skin) (1.2 * skin))) "#c99859"
  , timber "door/step" (upright 0 0 (2.5 * skin))
      (Block (V3 (doorWidth + 4 * skin) step (6 * skin))) (stonework palette)
  , timber "door/hood" hoodPose hood (roofTiles palette)
  ]
  where
    timber role = ornament (mark "door" root) role "door"
    doorWidth = min (0.23 * facadeWidth) (0.55 * levelHeight)
    doorHeight = 0.71 * levelHeight
    step = 0.048 * levelHeight
    hoodY = 0.83 * levelHeight
    hoodDepth = min (0.20 * levelHeight) (0.15 * facadeWidth)
    hoodSize = V3 (doorWidth + 4 * skin) (2.2 * skin) hoodDepth
    (hoodPose, hood) = case style of
      Cottage -> (upright 0 hoodY (0.41 * hoodDepth), Roof hoodSize)
      Townhouse -> (upright 0 hoodY (0.31 * hoodDepth), Block hoodSize)
      Shopfront -> (Pose (V3 0 hoodY (0.44 * hoodDepth)) pi,
        Ramp (V3 (0.88 * facadeWidth) (3 * skin) hoodDepth))

window :: Site -> Palette -> Double -> Double -> Double -> [Part]
window site palette facadeWidth levelHeight skin =
  [ trim "frame" (upright 0 0 0)
      (Block (V3 (paneWidth + 2 * skin) (paneHeight + 2 * skin) skin)) (woodwork palette)
  , trim "glass" (upright 0 skin (0.75 * skin))
      (Block (V3 paneWidth paneHeight (skin / 2))) glass
  , trim "mullion" (upright 0 skin (1.15 * skin))
      (Block (V3 (0.7 * skin) paneHeight (skin / 2))) (woodwork palette)
  , trim "transom" (upright 0 (skin + 0.58 * paneHeight) (1.15 * skin))
      (Block (V3 paneWidth (0.55 * skin) (skin / 2))) (woodwork palette)
  , trim "sill" (upright 0 (-0.9 * skin) skin)
      (Block (V3 (paneWidth + 4 * skin) (0.9 * skin) (3.5 * skin))) (stonework palette)
  , shutter "left" (-shutterX)
  , shutter "right" shutterX
  ]
  where
    paneWidth = min (0.17 * facadeWidth) (0.48 * levelHeight)
    paneHeight = levelHeight * between site "height" 0.39 0.50
    shutterWidth = 0.40 * paneWidth
    shutterX = (paneWidth + shutterWidth) / 2 + 1.15 * skin
    shutter side x = trim ("shutter/" ++ side) (upright x (0.25 * skin) (0.50 * skin))
      (Block (V3 shutterWidth (paneHeight + skin) (1.4 * skin))) (shutters palette)
    trim name = ornament site name "window"
    glass
      | sample site "light" < 0.25 = blend 0.8 (stonework palette) "#eac18a"
      | otherwise = blend 0.77 (woodwork palette) "#52768a"
