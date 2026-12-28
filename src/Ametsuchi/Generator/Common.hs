module Ametsuchi.Generator.Common
  ( Site, fromNode, branch, shift, mark, material, recolour
  , structure, ornament, upright, blend, shade, sample, between
  , positive, finite, positiveSize, mixWord
  ) where

import Ametsuchi.Types
import Data.Bits (shiftR, xor)
import Data.Char (digitToInt, isHexDigit, ord)
import qualified Data.List as List
import Data.Word (Word64)
import Numeric (showHex)

data Site = Site
  { path :: !Key
  , source :: !Key
  , frame :: !Pose
  , material :: !Colour
  , use :: !Use
  , marks :: ![String]
  , entropy :: !Word64
  }

fromNode :: Int -> Node -> Site
fromNode worldSeed node = Site
  { path = nodeId node
  , source = nodeId node
  , frame = local node
  , material = colour node
  , use = usage node
  , marks = tags node
  , entropy = hashName (mixWord (fromIntegral worldSeed)) (nodeId node)
  }

branch :: Site -> Key -> Pose -> Site
branch site name placement = (shift site placement)
  { path = path site ++ '/' : name
  , entropy = hashName (entropy site) ('/' : name)
  }

shift :: Site -> Pose -> Site
shift site placement = site {frame = compose (frame site) placement}

mark :: String -> Site -> Site
mark name site = site {marks = addMark name (marks site)}

recolour :: Site -> Colour -> Site
recolour site tint = site {material = tint}

addMark :: String -> [String] -> [String]
addMark name existing
  | name `elem` existing = existing
  | otherwise = existing ++ [name]

structure, ornament :: Site -> Key -> String -> Pose -> Shape -> Colour -> Part
structure site = piece (use site) site
ornament = piece Scenic

piece :: Use -> Site -> Key -> String -> Pose -> Shape -> Colour -> Part
piece pieceUse site name kind placement geometry tint = Part
  { partId = path site ++ '/' : name
  , owner = source site
  , pose = compose (frame site) placement
  , shape = geometry
  , paint = tint
  , purpose = pieceUse
  , labels = addMark kind (marks site)
  }

upright :: Double -> Double -> Double -> Pose
upright x y z = Pose (V3 x y z) 0

-- Sampling by address keeps additions to one assembly from changing another.
sample :: Site -> Key -> Double
sample site name = fromIntegral bits / 9007199254740992
  where
    bits = mixWord (hashName (entropy site) ('|' : name)) `shiftR` 11

between :: Site -> Key -> Double -> Double -> Double
between site name low high = low + (high - low) * sample site name

hashName :: Word64 -> String -> Word64
hashName = List.foldl' step
  where
    step value char = (value `xor` fromIntegral (ord char)) * 1099511628211

mixWord :: Word64 -> Word64
mixWord word = second `xor` (second `shiftR` 31)
  where
    first = (word `xor` (word `shiftR` 30)) * 0xbf58476d1ce4e5b9
    second = (first `xor` (first `shiftR` 27)) * 0x94d049bb133111eb

blend :: Double -> Colour -> Colour -> Colour
blend weight base accent = case (rgb base, rgb accent) of
  (Just (r, g, b), Just (u, v, w)) -> '#' : hex (mix r u) ++ hex (mix g v) ++ hex (mix b w)
  _ -> base
  where
    ratio = max 0 (min 1 weight)
    mix from to = round (fromIntegral from + ratio * fromIntegral (to - from))
    hex :: Int -> String
    hex channel = case showHex channel "" of
      [digit] -> ['0', digit]
      digits -> digits

rgb :: Colour -> Maybe (Int, Int, Int)
rgb ['#', r, rr, g, gg, b, bb]
  | all isHexDigit [r, rr, g, gg, b, bb] = Just (channel r rr, channel g gg, channel b bb)
  where
    channel hi lo = 16 * digitToInt hi + digitToInt lo
rgb _ = Nothing

shade :: Double -> Colour -> Colour
shade amount base
  | amount < 0 = blend (-amount) base "#000000"
  | otherwise = blend amount base "#ffffff"

finite, positive :: Double -> Bool
finite value = not (isNaN value || isInfinite value)
positive value = finite value && value > 0

positiveSize :: V3 -> Bool
positiveSize (V3 x y z) = all positive [x, y, z]
