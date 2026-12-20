-- | The exact train-window and cart-clearance example. The observation
-- uses a wall in a single plane. 'streetWorld' builds the editable scene.
module Ametsuchi.Observe.Street
  ( Street
  , mkStreet
  , StreetError (..)
  , streetDepth
  , streetCentre
  , streetWidth
  , streetOverhang
  , Train
  , mkTrain
  , Cart
  , mkCart
  , StreetTrial (..)
  , LampWindow
  , mkLampWindow
  , windowStart
  , windowEnd
  , inLampWindow
  , StreetObservation (..)
  , observeStreet
  , fitStreetWindow
  , StreetGoal (..)
  , streetChecks
  , baselineTrial
  , initialStreet
  , movedStreet
  , streetAlternatives
  , referenceGoal
  , solveStreet
  , streetWorld
  , streetLamp
  , streetEyeAt
  ) where

import qualified Ametsuchi.Compile as Compile
import Ametsuchi.Observe
  ( Check, Observation (Observation), SearchReport, TimedEye (TimedEye), expect, searchWorlds )
import Ametsuchi.Types
  ( Colour, Form (Group, Primitive), Key, Node (Node), Pose (Pose)
  , Shape (..), Use (..), V3 (..), World (World)
  )
import Data.Ratio ((%))
import Numeric.Natural (Natural)

-- | Metres. The plane lies between the line of travel and the lamp.
data Street = Street !Rational !Rational !Rational !Rational deriving (Eq, Show)

data StreetError
  = DepthOutsideTrackAndLamp !Rational
  | NonPositiveRoadWidth !Rational
  | InvalidOverhang !Rational
  | LayoutOutsideExportPrecision
  | InvalidStreetPreview ![String]
  | StationaryTrain
  | NonPositiveCartWidth !Rational
  | NonPositiveCartHeight !Rational
  | NegativeCartMargin !Rational
  deriving (Eq, Show)

mkStreet :: Rational -- ^ Depth from the track.
  -> Rational -- ^ Lateral centre of the alley.
  -> Rational -- ^ Clear width at ground level.
  -> Rational -- ^ Projection of each upper storey into the alley.
  -> Either StreetError Street
mkStreet depth centre width overhang
  | depth <= 0 || depth >= lampDepth = Left (DepthOutsideTrackAndLamp depth)
  | width <= 0 = Left (NonPositiveRoadWidth width)
  | overhang < 0 || 2 * overhang >= width = Left (InvalidOverhang overhang)
  | not (canExport result) = Left LayoutOutsideExportPrecision
  | Left problems <- Compile.compile (streetWorld result) = Left (InvalidStreetPreview problems)
  | otherwise = Right result
  where result = Street depth centre width overhang

streetDepth, streetCentre, streetWidth, streetOverhang :: Street -> Rational
streetDepth (Street depth _ _ _) = depth
streetCentre (Street _ centre _ _) = centre
streetWidth (Street _ _ width _) = width
streetOverhang (Street _ _ _ overhang) = overhang

-- | A train moves along X with constant signed velocity. The eye is 6 m
-- above the track. The first two arguments give a time and its X position.
data Train = Train !Rational !Rational !Rational deriving (Eq, Show)

mkTrain :: Rational -> Rational -> Rational -> Either StreetError Train
mkTrain start x velocity
  | velocity == 0 = Left StationaryTrain
  | otherwise = Right (Train start x velocity)

-- | Width, height, and requested margin on each side of a centred cart.
data Cart = Cart !Rational !Rational !Rational deriving (Eq, Show)

mkCart :: Rational -> Rational -> Rational -> Either StreetError Cart
mkCart width height margin
  | width <= 0 = Left (NonPositiveCartWidth width)
  | height <= 0 = Left (NonPositiveCartHeight height)
  | margin < 0 = Left (NegativeCartMargin margin)
  | otherwise = Right (Cart width height margin)

data StreetTrial = StreetTrial
  { trialTrain :: !Train
  , trialCart :: !Cart
  } deriving (Eq, Show)

-- | Open interval in seconds. Its edges belong to the occluding wall.
data LampWindow = LampWindow !Rational !Rational deriving (Eq, Show)

mkLampWindow :: Rational -> Rational -> Either String LampWindow
mkLampWindow start end
  | start < end = Right (LampWindow start end)
  | otherwise = Left "The visible window must end after it starts."

windowStart, windowEnd :: LampWindow -> Rational
windowStart (LampWindow start _) = start
windowEnd (LampWindow _ end) = end

inLampWindow :: Rational -> LampWindow -> Bool
inLampWindow t (LampWindow start end) = start < t && t < end

data StreetObservation = StreetObservation
  { streetWindow :: !LampWindow
  , cartClear :: !Bool
  } deriving (Eq, Show)

-- | Back-project the open aperture from the lamp to the track. All
-- arithmetic up to the editable scene is exact. A cart reaching the
-- underside of an overhang needs space in the upper aperture too.
observeStreet :: Street -> StreetTrial -> StreetObservation
observeStreet street (StreetTrial (Train referenceTime referenceX velocity) (Cart width height margin)) =
  StreetObservation (LampWindow (min first lastTime) (max first lastTime)) (availableWidth >= width + 2 * margin)
  where
    portion = streetDepth street / lampDepth
    halfOpening = streetWidth street / 2 - streetOverhang street
    first = edgeTime (streetCentre street - halfOpening)
    lastTime = edgeTime (streetCentre street + halfOpening)
    edgeTime edge =
      let trackX = (edge - portion * lampX) / (1 - portion)
      in referenceTime + (trackX - referenceX) / velocity
    availableWidth
      | height < overhangHeight = streetWidth street
      | otherwise = 2 * halfOpening

-- | Fit an opening to arbitrary target times at the requested row depth and
-- ground width. A desired opening wider than the road cannot be made with
-- an overhang. Use 'observeStreet' to check the cart after fitting.
fitStreetWindow :: Train -> LampWindow -> Rational -> Rational -> Either StreetError Street
fitStreetWindow train (LampWindow start end) depth width = mkStreet depth centre width overhang
  where
    portion = depth / lampDepth
    onWall t = (1 - portion) * trainXAt train t + portion * lampX
    first = onWall start
    lastEdge = onWall end
    centre = (first + lastEdge) / 2
    overhang = (width - abs (lastEdge - first)) / 2

data StreetGoal = StreetGoal
  { wantedWindow :: !(Maybe LampWindow)
  , wantedCartClearance :: !(Maybe Bool)
  } deriving (Eq, Show)

-- | A goal can constrain the lamp, the cart, or both. Use the same checks
-- with 'Ametsuchi.Observe.searchInputs' to vary the train or cart.
streetChecks :: StreetGoal -> [Check Street StreetTrial]
streetChecks goal = windowCheck ++ clearanceCheck
  where
    windowCheck = [expect window target | Just target <- [wantedWindow goal]]
    clearanceCheck = [expect clearance target | Just target <- [wantedCartClearance goal]]
    window = Observation "Lamp window" (\street trial -> Right (streetWindow (observeStreet street trial)))
    clearance = Observation "Cart clearance" (\street trial -> Right (cartClear (observeStreet street trial)))

baselineTrial :: StreetTrial
baselineTrial = StreetTrial (Train 4 0 6) (Cart 3 3 (1 % 4))

initialStreet, movedStreet :: Street
initialStreet = Street 20 4 4 0
movedStreet = Street 40 4 4 0

-- | The relocated row admits thirteen lateral positions and eight
-- combinations of ground width and overhang, for 104 layouts.
streetAlternatives :: [Street]
streetAlternatives =
  [ Street (streetDepth movedStreet) centre width overhang
  | centre <- [0 .. 12]
  , width <- [2, 3, 4]
  , overhang <- [0, 1 % 2, 1]
  , width > 2 * overhang
  ]

referenceGoal :: StreetGoal
referenceGoal = StreetGoal (Just (streetWindow reference)) (Just (cartClear reference))
  where reference = observeStreet initialStreet baselineTrial

solveStreet :: Natural -> StreetGoal -> SearchReport Street StreetTrial
solveStreet budget goal = searchWorlds budget (streetChecks goal) baselineTrial streetAlternatives

lampX, lampDepth, eyeHeight, overhangHeight :: Rational
lampX = 12
lampDepth = 60
eyeHeight = 6
overhangHeight = 4

streetLamp :: V3
streetLamp = metres lampX eyeHeight lampDepth

streetEyeAt :: Train -> Rational -> TimedEye
streetEyeAt train t = TimedEye (fromRational t) (metres (trainXAt train t) eyeHeight 0)

trainXAt :: Train -> Rational -> Rational
trainXAt (Train referenceTime referenceX velocity) t = referenceX + velocity * (t - referenceTime)

metres :: Rational -> Rational -> Rational -> V3
metres x y z = V3 (fromRational x) (fromRational y) (fromRational z)

-- Keep the opening representable by the geometry used for the editable
-- scene, including the addition of child poses to the row's world pose.
canExport :: Street -> Bool
canExport street = depth > 0 && depth < fromRational lampDepth && leftEdge < rightEdge
  where
    depth, centre :: Double
    depth = fromRational (streetDepth street)
    centre = fromRational (streetCentre street)
    halfWall = fromRational ((wallWidth + streetOverhang street) / 2)
    leftCentre = centre - fromRational (upperCentre street)
    rightCentre = centre + fromRational (upperCentre street)
    leftEdge = leftCentre + halfWall
    rightEdge = rightCentre - halfWall

wallWidth :: Rational
wallWidth = 12

lowerCentre, upperCentre :: Street -> Rational
lowerCentre street = (streetWidth street + wallWidth) / 2
upperCentre street = lowerCentre street - streetOverhang street / 2

-- | An editable preview with a finite-thickness facade and stable part IDs.
-- The lamp's target ID is @signal-lamp@. Use 'Ametsuchi.Observe.traceSight'
-- on the compiled preview to measure the visibility of its actual shapes.
streetWorld :: Street -> World
streetWorld street = World 0 (fixed ++ [row] ++ wing "west" (-1) ++ wing "east" 1) []
  where
    row = Node "row" Nothing (Pose (metres (streetCentre street) 0 (streetDepth street)) 0)
      Group "#bba08c" Scenic ["alley"]
    wing name side =
      [ within "lower" (side * lowerCentre street) 0 1
          (Block (metres wallWidth overhangHeight 2)) "#a6806d"
      , within "upper" (side * upperCentre street) overhangHeight 0
          (Block (metres upperWidth 4 (1 % 5))) "#e6bd98"
      , within "lintel" (side * upperCentre street) 8 0
          (Block (metres upperWidth (1 % 5) (1 % 2))) "#547477"
      , within "sill" (side * lowerCentre street) (7 % 2) 0
          (Block (metres wallWidth (1 % 5) (1 % 3))) "#797871"
      ]
      where
        upperWidth = wallWidth + streetOverhang street
        within role x y z form paint = piece (name ++ "-" ++ role) (Just "row")
          (metres x y z) form paint Solid ["facade", role]
    fixed =
      [ piece "ground" Nothing (V3 5 (-0.3) 30) (Block (V3 100 0.3 80)) "#71817f" Solid ["ground"]
      , piece "rail-bed" Nothing (V3 5 0 0) (Block (V3 84 0.16 3.2)) "#43494d" Solid ["rail"]
      , rail "rail-near" (-0.72)
      , rail "rail-far" 0.72
      , piece "signal-base" Nothing (metres lampX 0 lampDepth) (Cylinder 1.05 0.4) "#52696c" Solid ["signal"]
      , piece "signal-tower" Nothing (metres lampX 0 lampDepth) (Cylinder 0.62 5.7) "#ced4cc" Solid ["signal"]
      , piece "signal-lamp" Nothing (metres lampX (eyeHeight - 3 % 10) lampDepth)
          (Ball 0.3) "#ffce64" Scenic ["signal", "lamp"]
      ]
    rail key z = piece key Nothing (V3 5 0.16 z) (Block (V3 84 0.12 0.14)) "#a3acb2" Solid ["rail"]

piece :: Key -> Maybe Key -> V3 -> Shape -> Colour -> Use -> [String] -> Node
piece key parentKey point form paint use labels =
  Node key parentKey (Pose point 0) (Primitive form) paint use labels
