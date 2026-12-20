-- | Metres, seconds, radians. Y points up. A pose locates the centre
-- of a shape's base. Positive yaw turns the local +Z direction towards +X.
module Ametsuchi.Types where

type Key = String

data V3 = V3 !Double !Double !Double deriving (Eq, Ord, Read, Show)
data Pose = Pose { position :: !V3, yaw :: !Double } deriving (Eq, Read, Show)
data Bounds = Bounds { lower :: !V3, upper :: !V3 } deriving (Eq, Show)

data Shape
  = Block !V3
  | Cylinder !Double !Double  -- ^ Radius, height.
  | Ball !Double
  | Ramp !V3                 -- ^ Rises from -Z to +Z.
  | Roof !V3                 -- ^ Gable with ridge parallel to X.
  deriving (Eq, Read, Show)

data Use = Solid | Scenic | Trigger deriving (Eq, Ord, Read, Show)
-- | A point expressed relative to a named node or generated part.
data Anchor = Anchor !Key !V3 deriving (Eq, Read, Show)

data Form
  = Group
  | Primitive !Shape
  | House !V3 !Int           -- ^ Size of walls, storeys.
  | Grove !Double !Double !Int -- ^ Width, depth, tree count.
  | Bridge !V3 !V3 !Double   -- ^ Endpoints in local space, width.
  | Terrain !V3 !Int         -- ^ Footprint with relief, subdivisions per axis.
  | Street !Int !Double      -- ^ House count, frontage pitch.
  | LinkedBridge !Anchor !Anchor !Double  -- ^ Keep the deck attached to both banks.
  deriving (Eq, Read, Show)

-- | Six hexadecimal sRGB digits prefixed by '#'.
type Colour = String

data Node = Node
  { nodeId :: !Key, parent :: !(Maybe Key), local :: !Pose
  , form :: !Form, colour :: !Colour, usage :: !Use, tags :: ![String]
  } deriving (Eq, Read, Show)

data Part = Part
  { partId :: !Key, owner :: !Key, pose :: !Pose, shape :: !Shape
  , paint :: !Colour, purpose :: !Use, labels :: ![String]
  } deriving (Eq, Read, Show)

-- | Persistent retouch in the generated part's frame. Hidden parts retain their identity.
data Touch = Touch
  { target :: !Key, offset :: !V3, tint :: !(Maybe Colour), hidden :: !Bool
  } deriving (Eq, Read, Show)

data World = World
  { seed :: !Int, nodes :: ![Node], touches :: ![Touch]
  } deriving (Eq, Read, Show)

data Edit = Put !Node | Remove !Key | Move !Key !Pose | Repaint !Key !Colour
          | Retouch !Touch | Clear !Key | Reseed !Int
          deriving (Eq, Read, Show)

identity :: Pose
identity = Pose (V3 0 0 0) 0

plus, minus :: V3 -> V3 -> V3
plus (V3 x y z) (V3 a b c) = V3 (x+a) (y+b) (z+c)
minus (V3 x y z) (V3 a b c) = V3 (x-a) (y-b) (z-c)

scale :: Double -> V3 -> V3
scale k (V3 x y z) = V3 (k*x) (k*y) (k*z)

rotate :: Double -> V3 -> V3
rotate a (V3 x y z) = V3 (x*cos a+z*sin a) y (z*cos a-x*sin a)

at :: Pose -> V3 -> V3
at (Pose p a) q = plus p (rotate a q)

compose :: Pose -> Pose -> Pose
compose p (Pose q b) = Pose (at p q) (yaw p+b)

unplace :: Pose -> V3 -> V3
unplace (Pose p a) q = rotate (-a) (minus q p)
