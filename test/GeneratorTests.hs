module GeneratorTests (tests) where

import Ametsuchi.Generator (expand)
import Ametsuchi.Geometry (topAt)
import Ametsuchi.Types
import Control.Monad (forM_, unless)
import Data.Char (isHexDigit)
import Data.List (find)
import qualified Data.Set as Set

tests :: IO ()
tests = do
  let group = node "group" Group
      stone = (node "stone" (Primitive (Ball 2))) { local = placed, usage = Trigger }
      bubble = Part "stone" "stone" placed (Ball 2) (colour stone) Trigger (tags stone)
  assert "group has no primitive volume" (null (expand 11 group))
  assert "primitive preserves ID, pose and metadata" (expand 11 stone == [bubble])

  testHouse
  testStreet
  testGrove
  testTerrain
  testBridge
  testInvalidForms

testHouse :: IO ()
testHouse = do
  let original = node "terrace" (House (V3 6 6 4) 2)
      parts = expand 13 original
  checkParts original parts
  walls <- named "terrace/walls" parts
  roof <- named "terrace/roof" parts
  door <- named "terrace/door" parts
  window <- named "terrace/front/1/left/glass" parts
  _ <- named "terrace/front/1/left/shutter/right" parts
  _ <- named "terrace/chimney/cap" parts
  assert "specified house envelope" (shape walls == Block (V3 6 6 4))
  assert "roof is on top of walls" (position (pose roof) == V3 0 6 0)
  assert "house body and roof are solid" (all ((== Solid) . purpose) [walls, roof])
  assert "entry and window furniture are scenic" (all ((== Scenic) . purpose) [door, window])
  assert "window labels identify its facade" (all (`elem` labels window) ["house", "front", "window"])
  let moved = expand 13 (original {local = placed})
  assert "moving the owner applies the same pose to every part"
    (length moved == length parts && and (zipWith movedPart parts moved))
  let tinted = expand 13 (original {colour = "#d77572"})
      paintedOnly first second = first {paint = paint second} == second
  assert "repainting preserves part geometry and IDs"
    (length tinted == length parts && and (zipWith paintedOnly parts tinted))
  let trigger = expand 13 (original {usage = Trigger})
  assert "trigger applies to mass and leaves detail scenic"
    (length (filter ((== Trigger) . purpose) trigger) == 2 && all ((/= Solid) . purpose) trigger)
  assert "scenic house has no solid parts"
    (all ((== Scenic) . purpose) (expand 13 (original {usage = Scenic})))
  assert "same ID and seed reproduce an assembly" (expand 13 original == parts)
  let reseeded = expand 247 original
  assert "reseed varies a house and keeps its addresses" (reseeded /= parts && ids parts == ids reseeded)
  let tallest = expand 13 (original {form = House (V3 6 36 4) 12})
  _ <- named "terrace/front/11/left/glass" tallest
  assert "maximum house has unique part IDs" (unique tallest)
  where
    movedPart original placedPart = placedPart {pose = pose original} == original
      && nearPose (compose placed (pose original)) (pose placedPart)

testStreet :: IO ()
testStreet = do
  let original = node "market" (Street 4 5.5)
      parts = expand 83 original
      appended = expand 83 (original {form = Street 7 5.5})
      wallId index = "market/house/" ++ show index ++ "/walls"
  checkParts original parts
  homes <- traverse (`named` parts) (map wallId ([0 .. 3] :: [Int]))
  let frontage = [x | Part {pose = Pose (V3 x _ _) _} <- homes]
      heights = [height | Part {shape = Block (V3 _ height _)} <- homes]
  assert "street plots lie on multiples of the frontage pitch" (frontage == [0, 5.5, 11, 16.5])
  assert "street develops several heights and finishes"
    (Set.size (Set.fromList heights) == 4 && Set.size (Set.fromList (map paint homes)) >= 3)
  assert "appending houses preserves earlier plots" (take (length parts) appended == parts)
  let largest = expand 83 (original {form = Street 128 5.5})
  assert "maximum street includes its final house with unique part IDs"
    (any ((== wallId (127 :: Int)) . partId) largest && unique largest)

testGrove :: IO ()
testGrove = do
  let original = node "woods" (Grove 19 12 24)
      parts = expand 23 original
      taller = expand 23 (original {form = Grove 19 12 36})
      trunks = filter ((== Solid) . purpose) parts
      trunkInside part = case (shape part, position (pose part)) of
        (Cylinder _ _, V3 x 0 z) -> abs x < 9.5 && abs z < 6
        _ -> False
  checkParts original parts
  _ <- named "woods/tree/0/crown" parts
  assert "every tree roots a collidable trunk inside the footprint"
    (length trunks == 24 && all trunkInside trunks)
  assert "the grove contains all three crown families"
    (all (`elem` concatMap labels parts) ["linden", "alder", "cedar"])
  assert "planting more trees preserves earlier trees" (take (length parts) taller == parts)
  let largest = expand 23 (original {form = Grove 155 110 1024})
  assert "maximum grove keeps all tree addresses" (length largest == 6144 && unique largest)

testTerrain :: IO ()
testTerrain = do
  let original = node "slope" (Terrain (V3 18 3 12) 6)
      parts = expand 31 original
      atHeight part = case shape part of
        Block (V3 width height depth) -> near width 3 && near depth 2 && height > 0 && height <= 3
        _ -> False
  checkParts original parts
  first <- named "slope/tile/0/0" parts
  final <- named "slope/tile/5/5" parts
  assert "terrain cells fill the authored footprint and relief" (length parts == 36 && all atHeight parts)
  assert "terrain corners are anchored in row-major local coordinates"
    (nearVector (position (pose first)) (V3 (-7.5) 0 (-5)) && nearVector (position (pose final)) (V3 7.5 0 5))
  let heights = [height | Part {shape = Block (V3 _ height _)} <- parts]
  assert "terrain has varied heights" (Set.size (Set.fromList heights) > 10)
  let largest = expand 31 (original {form = Terrain (V3 150 15 130) 64})
  assert "maximum terrain has 4096 cells" (length largest == 4096 && unique largest)

testBridge :: IO ()
testBridge = do
  let first = V3 (-4) 1.3 2
      higher = V3 5 4.3 (-3)
      level = V3 5 1.3 (-3)
      crossings =
        [ (crossingPose, from, to)
        | angle <- [0, 0.1, 0.47, 1.13, 4.8]
        , let crossingPose = placed {yaw = angle}
        , (from, to) <- [(first, level), (first, higher), (higher, first)]
        ]
  forM_ crossings $ \(crossingPose, from, to) -> do
    let original = (node "crossing" (Bridge from to 2.4)) {local = crossingPose}
        parts = expand 19 original
    checkParts original parts
    deck <- named "crossing/deck" parts
    plank <- named "crossing/plank/0" parts
    leg <- named "crossing/trestle/0/leg/right" parts
    assert "deck alone is solid"
      (filter ((/= Scenic) . purpose) parts == [deck] && purpose deck == Solid)
    assert "decorative planks and supports carry labels"
      ("plank" `elem` labels plank && "pier" `elem` labels leg)
    assert "deck top reaches both authored points after rotation" (matchesEndpoints deck crossingPose from to)
    forM_ [0, 0.01, 0.25, 0.5, 0.75, 0.99, 1] $ \fraction -> do
      let V3 x y z = at crossingPose (plus from (scale fraction (minus to from)))
      assert "bridge collision follows a continuous grade between endpoints" (maybe False (near y) (topAt deck x z))
  let long = node "long" (Bridge (V3 0 0 0) (V3 1e6 4 7400) 4)
      longParts = expand 19 long
  assert "long span details are bounded independently from length"
    (length longParts == 169 && unique longParts)
  where
    matchesEndpoints deck crossingPose from to = case deckTips deck of
      Just (a, b) -> (nearVector a p && nearVector b q) || (nearVector b p && nearVector a q)
      Nothing -> False
      where
        p = at crossingPose from
        q = at crossingPose to
    deckTips deck = case shape deck of
      Block (V3 width height depth) | near width 2.4 -> Just (atTip height (-depth / 2), atTip height (depth / 2))
      Ramp (V3 width height depth) | near width 2.4 -> Just (atTip 0 (-depth / 2), atTip height (depth / 2))
      _ -> Nothing
      where
        atTip y z = at (pose deck) (V3 0 y z)

testInvalidForms :: IO ()
testInvalidForms = forM_ malformed $ \badForm ->
  assert "unsupported procedural dimensions emit no parts" (null (expand 17 (node "bad" badForm)))
  where
    malformed =
      [ House (V3 1 2 3) 13
      , House (V3 1 (-2) 3) 1
      , Street 129 5
      , Street 8 0
      , Grove 9 9 1025
      , Terrain (V3 9 1 9) 65
      , Terrain (V3 9 0 9) 8
      , Bridge (V3 0 0 0) (V3 0 4 0) 2
      , Bridge (V3 0 0 0) (V3 10 0 0) (-1)
      ]

node :: Key -> Form -> Node
node key geometry = Node key Nothing identity geometry "#a58e73" Solid ["trial", "diorama"]

placed :: Pose
placed = Pose (V3 8 5 (-11)) 0.47

named :: Key -> [Part] -> IO Part
named key parts = case find ((== key) . partId) parts of
  Just part -> pure part
  Nothing -> fail ("Missing generated part " ++ key)

ids :: [Part] -> Set.Set Key
ids = Set.fromList . map partId

unique :: [Part] -> Bool
unique parts = length parts == Set.size (ids parts)

checkParts :: Node -> [Part] -> IO ()
checkParts original parts = do
  assert "generated part IDs are unique" (unique parts)
  assert "every part preserves owner and labels"
    (all (\part -> owner part == nodeId original && all (`elem` labels part) (tags original)) parts)
  assert "generated parts have valid dimensions and colours"
    (all (\part -> goodShape (shape part) && goodColour (paint part)) parts)
  where
    goodShape geometry = case geometry of
      Block size -> goodSize size
      Cylinder radius height -> all positive [radius, height]
      Ball radius -> positive radius
      Ramp size -> goodSize size
      Roof size -> goodSize size
    goodSize (V3 x y z) = all positive [x, y, z]
    positive value = value > 0 && not (isInfinite value)
    goodColour ('#' : digits) = length digits == 6 && all isHexDigit digits
    goodColour _ = False

nearPose :: Pose -> Pose -> Bool
nearPose (Pose p a) (Pose q b) = nearVector p q && near a b

nearVector :: V3 -> V3 -> Bool
nearVector (V3 x y z) (V3 a b c) = near x a && near y b && near z c

near :: Double -> Double -> Bool
near a b = abs (a - b) < 1e-10

assert :: String -> Bool -> IO ()
assert message condition = unless condition (fail message)
