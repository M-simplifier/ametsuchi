# Walk a valley with ground, decks and districts

Follow the valley floor from the trailhead, cross a two-metre-wide footbridge over a channel, then take a lift from the bank to the lookout. The example checks what can support the player along the route and how their feet move with the lift. [Valley.hs](../examples/Valley.hs)

## Run the walk

From the repository root, run the example with GHC 9.6 or later.

```sh
runghc -XGHC2021 -isrc examples/Valley.hs
```

The program checks each result before printing it. Heights and positions are in metres, velocity is in metres per second, and Y points up.

```text
Trailhead, z = 5 -> Just (GroundLevel 2.0)
Below the bridge, y = 1.75 -> Nothing
Above the bridge, y = 3 -> Just (DeckLevel Footbridge 2.0 WoodenStep)
Beside the bridge, x = 1.25 -> Nothing
Gorge bank, x = 4 -> Just (GroundLevel 3.0)
Board the lift at t = 0 -> Just (DeckLevel Lift 2.0 MetalStep)
Raised lift at t = 2 -> Just (DeckLevel Lift 6.0 MetalStep)
Same probe with the lift disabled -> Just (GroundLevel 2.0)
Ride for two seconds -> Just (Motion {landing = (1.5,6.0,17.25), velocity = (0.5,2.0,0.5)})
District at z = 18.25 -> Nothing
Lookout seam, z in metres -> Just 24.25
Footing on arrival -> Just (GroundLevel 6.0)
```

## Find a place to land

`Atlas.locate` uses the player's Z coordinate to select a district. Each district carries both its `Ground` and its stack of `Surface` decks.

| Z interval | District | Walkable features |
| --- | --- | --- |
| `[0, 8)` | Trailhead | A broad floor at Y = 2 with rising sides |
| `[8, 18)` | Gorge | A channel cut into the floor, a footbridge and a lift |
| `[18, 24)` | Unowned | The gap across the authored travel seam |
| `[24, 34)` | Lookout | A floor at Y = 6 with the same rising sides |

`Ground.cut` returns `Nothing` inside the channel. `Surface.nearestBelow` can still find the bridge at Y = 2 if the player's feet are above the deck and within its footprint. The example keeps the highest available support below the probe, preferring the deck when it is flush with the ground so a character can board the lift. The probe at X = 1.25 steps past the rail-free edge and finds no support. The probe at X = 4 reaches the bank again.

When the controller allows travel to the next district, `Atlas.after` chooses the next stop and `Atlas.crossing` carries the remaining distance through the seam. A step ending 0.25 m past the Gorge boundary arrives at Z = 24.25 in the Lookout, where the same footing query finds a floor at Y = 6. The two districts can occupy separate ranges while remaining adjacent in the game's travel order.

## Ride a deck using the game's own types

```haskell
data Deck = Footbridge | Lift deriving (Eq, Show)
data Footstep = WoodenStep | MetalStep deriving (Eq, Show)

data Frame = Frame
  { elapsed :: !Double
  , liftEnabled :: !Bool
  }

type Walkable = Surface.Surface Deck Double Footstep
```

The lift is a `Surface.Region Frame Walkable`. Its function takes the game's clock and switch state and returns a deck at the corresponding position. The bridge is constant and combines with the lift using `<>`. The resulting deck still carries a `Deck` identity and a `Footstep` value that gameplay code can pattern-match. The typed function can live alongside the controller and physics queries. The world JSON format provides a data exchange for authored geometry and edits. [World and edit JSON](format.md)

At boarding, `Surface.toLocal` records the foot contact relative to the deck. At the next frame, the example finds the same `Lift` key and uses `Surface.follow` to obtain the world-space contact and its average movement velocity between the two samples. The off-centre foot lands at `(1.5, 6, 17.25)` after two seconds and inherits `(0.5, 2, 0.5)` m/s if the controller uses the deck's velocity on departure. With the lift disabled, the same probe finds the ground four metres below it.
