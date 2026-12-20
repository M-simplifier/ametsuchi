module Ametsuchi.Export.Plan (plan) where

import Ametsuchi.Geometry (bounds)
import Ametsuchi.Json (J (Arr, Str), encode)
import Ametsuchi.Types
  ( Bounds (..), Part (..), Pose (..), Shape (..), Use (..), V3 (..), at )
import Data.Char (isAlphaNum, isAscii, isHexDigit, ord)
import Data.List (intercalate, sortOn)
import qualified Data.List as List
import Numeric (showFFloat, showGFloat, showHex)

-- | Top-down SVG. +X points right and +Z points down. The symbols use the
-- analytic footprints, and each part carries its ID, source node and tags.
plan :: [Part] -> String
plan parts = unlines
  [ "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"960\" height=\"672\" viewBox=\"0 0 960 672\" role=\"img\" aria-labelledby=\"plan-title plan-desc\">"
  , "<title id=\"plan-title\">Ametsuchi plan</title>"
  , "<desc id=\"plan-desc\">Top view in metres. Positive X points right and positive Z points down.</desc>"
  , "<style>"
  , "text{font-family:Arial,sans-serif;fill:#e7eef2}"
  , ".caption{font-size:13px;fill:#a8bbc8}"
  , ".footprint{stroke:#e7eef2;stroke-opacity:.42;stroke-width:.8}"
  , ".part:hover > .footprint{stroke:#fff4b0;stroke-opacity:1;stroke-width:2}"
  , ".part[data-use=trigger] > .footprint{fill-opacity:.18;stroke-opacity:.85;stroke-dasharray:4 3}"
  , ".detail{fill:none;stroke:#18232e;stroke-opacity:.75;stroke-width:1.3;pointer-events:none}"
  , ".label{font-size:11px;font-weight:bold;paint-order:stroke;stroke:#16212b;stroke-width:2.8;stroke-linejoin:round;pointer-events:none}"
  , "</style>"
  , "<rect width=\"960\" height=\"672\" fill=\"#17232d\"/>"
  , "<text x=\"36\" y=\"47\" font-size=\"26\" font-weight=\"bold\">Ametsuchi plan</text>"
  , "<text class=\"caption\" x=\"924\" y=\"47\" text-anchor=\"end\">" ++ partCount ++ "</text>"
  , "<rect x=\"36\" y=\"80\" width=\"888\" height=\"528\" fill=\"#101a23\"/>"
  , "<defs><clipPath id=\"plot\"><rect x=\"36\" y=\"80\" width=\"888\" height=\"528\"/></clipPath></defs>"
  , "<g clip-path=\"url(#plot)\">"
  , grid view step
  , content
  , "</g>"
  , "<rect x=\"36\" y=\"80\" width=\"888\" height=\"528\" fill=\"none\" stroke=\"#435966\" pointer-events=\"none\"/>"
  , "<g fill=\"none\" stroke=\"#a8bbc8\" stroke-width=\"1.25\">"
  , "<path d=\"M49 633 h23 l-4 -4 m4 4 l-4 4 M49 633 v19 l-4 -4 m4 4 l4 -4\"/>"
  , "</g>"
  , "<text class=\"caption\" x=\"79\" y=\"637\">+X</text>"
  , "<text class=\"caption\" x=\"60\" y=\"657\">+Z</text>"
  , scaleBar view step
  , "</svg>"
  ]
 where
  count = length parts
  partCount = show count ++ if count == 1 then " visible part" else " visible parts"
  view = frame parts
  step = gridStep (46 * metresPerUnit view)
  content = case sortOn drawOrder parts of
    [] -> "<text class=\"caption\" x=\"480\" y=\"344\" text-anchor=\"middle\">No visible parts</text>"
    sorted -> concatMap (drawPart view (count <= 24)) sorted
  drawOrder part = let V3 _ high _ = upper (bounds part) in (high, partId part)

data View = View { centreX :: !Double, centreZ :: !Double, metresPerUnit :: !Double }

frame :: [Part] -> View
frame [] = View 0 0 0.1
frame (first : rest) = View (minX / 2 + maxX / 2) (minZ / 2 + maxZ / 2) fit
 where
  Bounds (V3 minX _ minZ) (V3 maxX _ maxZ) = List.foldl' cover (bounds first) rest
  cover (Bounds (V3 ax _ az) (V3 bx _ bz)) part =
    let Bounds (V3 cx _ cz) (V3 dx _ dz) = bounds part
    in Bounds (V3 (min ax cx) 0 (min az cz)) (V3 (max bx dx) 0 (max bz dz))
  fit = max 1e-12 (max ((maxX - minX) / 824) ((maxZ - minZ) / 464))

project :: View -> V3 -> (Double, Double)
project view (V3 x _ z) = (480 + (x - centreX view) / unit, 344 + (z - centreZ view) / unit)
 where
  unit = metresPerUnit view

gridStep :: Double -> Double
gridStep desired
  | desired <= power = power
  | desired <= 2 * power = 2 * power
  | desired <= 5 * power = 5 * power
  | otherwise = 10 * power
 where
  power = 10 ** fromIntegral (floor (logBase 10 desired) :: Int)

grid :: View -> Double -> String
grid view step = "<g stroke=\"#2c3c48\" stroke-width=\".75\" pointer-events=\"none\">\n" ++
  concat [line (x, 80) (x, 608) | coordinate <- gridCoordinates (centreX view) 444
          , let (x, _) = project view (V3 coordinate 0 0)] ++
  concat [line (36, z) (924, z) | coordinate <- gridCoordinates (centreZ view) 264
          , let (_, z) = project view (V3 0 0 coordinate)] ++ "</g>"
 where
  gridCoordinates centre halfSpan =
    [fromIntegral multiple * step | multiple <- [ceiling ((centre - spanMetres) / step) ..
                                                  floor ((centre + spanMetres) / step)] :: [Integer]]
   where
    spanMetres = halfSpan * metresPerUnit view

scaleBar :: View -> Double -> String
scaleBar view step =
  "<g fill=\"none\" stroke=\"#a8bbc8\" stroke-width=\"1.25\">" ++
  line (left, 633) (924, 633) ++ line (left, 628) (left, 638) ++
  line (924, 628) (924, 638) ++ "</g>\n" ++
  "<text class=\"caption\"" ++ attr "x" (number ((left + 924) / 2)) ++
  " y=\"657\" text-anchor=\"middle\">" ++ distance ++ " m</text>"
 where
  left = 924 - step / metresPerUnit view
  distance
    | step >= 1 && step < 1e9 = show (round step :: Integer)
    | step >= 0.001 && step < 1 = showFFloat Nothing step ""
    | otherwise = showGFloat (Just 1) step ""

drawPart :: View -> Bool -> Part -> String
drawPart view labelGenerated part = "<g" ++
  attr "id" ("part-" ++ concatMap encodeKeyChar (partId part)) ++ " class=\"part\"" ++
  attr "data-part-id" (partId part) ++ attr "data-owner" (owner part) ++
  attr "data-use" use ++ attr "data-tags" (encode (Arr (map Str (labels part)))) ++ ">\n" ++
  "<title>" ++ xml (intercalate " · " (partId part : labels part)) ++ "</title>\n" ++
  silhouette ++ (if showLabel then caption else "") ++ "</g>\n"
 where
  use = case purpose part of
    Solid -> "solid"
    Scenic -> "scenic"
    Trigger -> "trigger"
  footprint = " class=\"footprint\"" ++ attr "fill" fill
  fill = case paint part of
    colourText@('#' : digits) | length digits == 6 && all isHexDigit digits -> colourText
    _ -> "#a0a0a0"
  localPoint x z = project view (at (pose part) (V3 x 0 z))
  (xCentre, zCentre) = project view (position (pose part))
  (room, silhouette) = case shape part of
    Block (V3 width _ depth) -> (min width depth, rectangle width depth)
    Cylinder radius _ -> (2 * radius, circle radius)
    Ball radius -> (2 * radius, circle radius)
    Roof (V3 width _ depth) ->
      (min width depth, rectangle width depth ++ detail (localPoint (-width / 2) 0) (localPoint (width / 2) 0))
    Ramp (V3 width _ depth) ->
      let tip = localPoint 0 (depth / 4)
      in (min width depth, rectangle width depth ++ detail (localPoint 0 (-depth / 4)) tip ++
           detail (localPoint (-width / 8) (depth / 8)) tip ++ detail (localPoint (width / 8) (depth / 8)) tip)
  circle radius = "<circle" ++ footprint ++ attr "cx" (number xCentre) ++ attr "cy" (number zCentre) ++
    attr "r" (number (radius / metresPerUnit view)) ++ "/>\n"
  rectangle width depth = "<polygon" ++ footprint ++ attr "points" (unwords (map pointText corners)) ++ "/>\n"
   where
    w = width / 2
    d = depth / 2
    corners = [localPoint (-w) (-d), localPoint w (-d), localPoint w d, localPoint (-w) d]
  labelWidth = 6.4 * fromIntegral (length (partId part)) + 20
  showLabel = (labelGenerated || partId part == owner part) &&
    room / metresPerUnit view >= labelWidth
  caption = "<text class=\"label\" text-anchor=\"middle\"" ++ attr "x" (number xCentre) ++
    attr "y" (number (zCentre + 4)) ++ ">" ++ xml (partId part) ++ "</text>\n"
  detail a b = "<g class=\"detail\">" ++ line a b ++ "</g>\n"

pointText :: (Double, Double) -> String
pointText (x, z) = number x ++ "," ++ number z

line :: (Double, Double) -> (Double, Double) -> String
line (x1, y1) (x2, y2) = "<line" ++ attr "x1" (number x1) ++ attr "y1" (number y1) ++
  attr "x2" (number x2) ++ attr "y2" (number y2) ++ "/>\n"

number :: Double -> String
number value = showFFloat (Just 5) value ""

encodeKeyChar :: Char -> String
encodeKeyChar c
  | isAscii c && (isAlphaNum c || c == '-') = [c]
  | otherwise = '_' : showHex (ord c) "_"

attr :: String -> String -> String
attr key value = " " ++ key ++ "=\"" ++ xml value ++ "\""

xml :: String -> String
xml = concatMap escape
 where
  escape '&' = "&amp;"
  escape '<' = "&lt;"
  escape '>' = "&gt;"
  escape '"' = "&quot;"
  escape '\'' = "&apos;"
  escape c
    | c `elem` "\t\n\r" = "&#x" ++ showHex (ord c) ";"
    | (0x20 <= value && value <= 0xd7ff) || (0xe000 <= value && value <= 0xfffd) || value >= 0x10000 = [c]
    | otherwise = "&#xfffd;"
   where
    value = ord c
