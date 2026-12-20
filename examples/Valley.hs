module Main (main) where

import qualified Ametsuchi.Atlas as Atlas
import qualified Ametsuchi.Ground as Ground
import qualified Ametsuchi.Surface as Surface
import Control.Monad (guard, unless)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty(..))

data District = Trailhead | Gorge | Lookout deriving (Eq, Ord, Show)
data Deck = Footbridge | Lift deriving (Eq, Show)
data Footstep = WoodenStep | MetalStep deriving (Eq, Show)

data Frame = Frame
  { elapsed :: !Double
  , liftEnabled :: !Bool
  }

type Point = (Double, Double, Double)
type Walkable = Surface.Surface Deck Double Footstep

data Patch = Patch
  { groundField :: Ground.Ground Double
  , walkableDecks :: Surface.Region Frame Walkable
  }

type Valley = Atlas.Atlas District Double Patch

data Footing = GroundLevel !Double | DeckLevel !Deck !Double !Footstep
  deriving (Eq, Show)

valley :: Either (NonEmpty (Atlas.AtlasIssue District)) Valley
valley = Atlas.atlas bands (Trailhead :| [Gorge, Lookout])
  where
    bands = Atlas.Band Trailhead 0 8 (Patch (bank 2) mempty) :|
      [ Atlas.Band Gorge 8 18 (Patch (Ground.cut river (bank 2)) (bridge <> liftDeck))
      , Atlas.Band Lookout 24 34 (Patch (bank 6) mempty)
      ]
    river x z = abs x < 4 && z >= 8 && z < 14

bank :: Double -> Ground.Ground Double
bank base = Ground.liftGround raise (Ground.plane base)
  where
    raise x _ level = level + 0.5 * max 0 (abs x - 2)

bridge :: Surface.Region Frame Walkable
bridge = Surface.region $ const
  [Surface.flat Footbridge (0, 2, 11) (1, 3) Surface.Rectangle WoodenStep]

liftDeck :: Surface.Region Frame Walkable
liftDeck = Surface.filterRegion (\frame _ -> liftEnabled frame) $ Surface.region $ \frame ->
  let progress = max 0 (min 1 (elapsed frame / 2))
  in [Surface.flat Lift (progress, 2 + 4 * progress, 16 + progress)
        (1, 1) Surface.Rectangle MetalStep]

footing :: Valley -> Frame -> Point -> Maybe Footing
footing world frame point@(x, y, z) = do
  patch <- Atlas.contents <$> Atlas.locate world z
  let ground = do
        height <- Ground.sample (groundField patch) x z
        guard (height <= y)
        pure height
      decks = Surface.sampleRegion (walkableDecks patch) frame
  case Surface.nearestBelow 0 point decks of
    Just deck | maybe True (<= Surface.elevation deck) ground ->
      Just (DeckLevel (Surface.surfaceKey deck) (Surface.elevation deck) (Surface.material deck))
    _ -> GroundLevel <$> ground

ride :: Valley -> Frame -> Frame -> Point -> Maybe (Surface.Motion Double)
ride world before after point@(x, _, z) = do
  DeckLevel key height _ <- footing world before point
  patch <- Atlas.contents <$> Atlas.locate world z
  let deckAt frame = List.find ((== key) . Surface.surfaceKey)
        (Surface.sampleRegion (walkableDecks patch) frame)
  old <- deckAt before
  new <- deckAt after
  let localFoot = Surface.toLocal old (x, height, z)
  Surface.follow (elapsed after - elapsed before) old new localFoot

main :: IO ()
main = do
  world <- either (fail . show) pure valley
  let lower = Frame 0 True
      upper = Frame 2 True
      disabled = Frame 2 False
      boarding = (0.5, 2, 16.25)
      raisedDeck = (1.5, 6, 17.25)

  check "Trailhead, z = 5" (Just (GroundLevel 2))
    (footing world lower (0, 3, 5))
  check "Below the bridge, y = 1.75" Nothing
    (footing world lower (0, 1.75, 11))
  check "Above the bridge, y = 3" (Just (DeckLevel Footbridge 2 WoodenStep))
    (footing world lower (0, 3, 11))
  check "Beside the bridge, x = 1.25" Nothing
    (footing world lower (1.25, 3, 11))
  check "Gorge bank, x = 4" (Just (GroundLevel 3))
    (footing world lower (4, 4, 11))

  check "Board the lift at t = 0" (Just (DeckLevel Lift 2 MetalStep))
    (footing world lower boarding)
  check "Raised lift at t = 2" (Just (DeckLevel Lift 6 MetalStep))
    (footing world upper raisedDeck)
  check "Same probe with the lift disabled" (Just (GroundLevel 2))
    (footing world disabled raisedDeck)
  check "Ride for two seconds" (Just (Surface.Motion raisedDeck (0.5, 2, 0.5)))
    (ride world lower upper boarding)

  let pastGorge = 18.25
      arrival = Atlas.after world Gorge >>= \next -> Atlas.crossing world Gorge next pastGorge
  check "District at z = 18.25" Nothing
    (Atlas.district <$> Atlas.locate world pastGorge)
  check "Lookout seam, z in metres" (Just 24.25) arrival
  check "Footing on arrival" (Just (GroundLevel 6))
    (arrival >>= \z -> footing world upper (1.5, 6, z))

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected observed = do
  unless (observed == expected) $
    fail (label ++ " expected " ++ show expected ++ " but got " ++ show observed)
  putStrLn (label ++ " -> " ++ show observed)
