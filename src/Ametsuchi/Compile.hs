-- | Resolve named relationships before rendering. Failed proposals leave the
-- source, including hand edits with missing targets, in the caller's hands.
module Ametsuchi.Compile
  ( Build, compile, rebuild, source, parts, part, absolute, revision
  , changedGenerators, index, Delta(..), difference, apply, merge
  ) where

import Ametsuchi.Types
import Ametsuchi.Codec (worldJson)
import Ametsuchi.Json (encode)
import Ametsuchi.Generator (expand)
import Ametsuchi.Geometry (bounds)
import qualified Ametsuchi.Spatial as Spatial
import Control.Monad (foldM, unless)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Char (isHexDigit, isSpace, isControl, ord)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Numeric (showHex)

data Chunk = Chunk !Node ![Part] !(M.Map Key Touch) !(M.Map Key Part)
data Build = Build !World !(M.Map Key Chunk) [Key] (Spatial.Index Part) String
data Delta = Delta { added :: [Key], removed :: [Key], modified :: [Key] }
  deriving (Eq, Show)

source :: Build -> World
source (Build w _ _ _ _) = w

-- | Excludes hidden parts. Order depends only on the owner and part keys.
parts :: Build -> [Part]
parts (Build _ cs _ _ _) = flatten cs

flatten :: M.Map Key Chunk -> [Part]
flatten cs = concat [M.elems ps | Chunk _ _ _ ps <- M.elems cs]

part :: Build -> Key -> Maybe Part
part (Build _ cs _ _ _) key = do
  Chunk _ _ _ ps <- M.lookup (root key) cs
  M.lookup key ps

absolute :: Build -> Key -> Maybe Pose
absolute (Build _ cs _ _ _) = frameIn cs

frameIn :: M.Map Key Chunk -> Key -> Maybe Pose
frameIn cs key = do
  Chunk n _ _ ps <- M.lookup (root key) cs
  if key == nodeId n then pure (local n) else pose <$> M.lookup key ps

index :: Build -> Spatial.Index Part
index (Build _ _ _ tree _) = tree

-- | Generators evaluated in this build. Retouching reuses their raw output.
changedGenerators :: Build -> [Key]
changedGenerators (Build _ _ fresh _ _) = fresh

-- | Compact edit precondition, not authentication or an integrity proof.
revision :: Build -> String
revision (Build _ _ _ _ r) = r

stamp :: World -> String
stamp w = "w1-" ++ showHex h "" ++ "-" ++ show (BS.length bytes)
  where bytes = TE.encodeUtf8 (T.pack (encode (worldJson w)))
        h = BS.foldl' (\v c -> xor v (fromIntegral c) * 1099511628211)
             (14695981039346656037 :: Word64) bytes

root :: Key -> Key
root = takeWhile (/='/')

scalar :: Double -> Bool
scalar a = abs a <= 1e9

validPoint :: V3 -> Bool
validPoint (V3 a b c) = all scalar [a,b,c]

validPose :: Pose -> Bool
validPose (Pose p a) = validPoint p && scalar a

positive :: Double -> Bool
positive x = x >= 1e-6 && x <= 1e7

size :: V3 -> Bool
size (V3 x y z) = all positive [x,y,z]

validForm :: Form -> Bool
validForm f = case f of
  Group -> True
  Primitive p -> case p of
    Block v -> size v
    Ramp v -> size v
    Roof v -> size v
    Cylinder r h -> positive r && positive h
    Ball r -> positive r
  House v n -> size v && count 12 n
  Grove w d n -> positive w && positive d && count 1024 n
  Bridge a b w -> let V3 dx _ dz = minus a b
                  in validPoint a && validPoint b && positive w && dx*dx + dz*dz >= 1e-12
  LinkedBridge (Anchor _ a) (Anchor _ b) w -> validPoint a && validPoint b && positive w
  Terrain v n -> size v && count 64 n
  Street n p -> count 128 n && positive p
  where count m n = n >= 1 && n <= m

colourOk :: Colour -> Bool
colourOk ('#':xs) = length xs == 6 && all isHexDigit xs
colourOk _ = False

validKey :: String -> Bool
validKey k = not (null k) && length k <= 192 && all ok k
  where ok c = not (isControl c || isSpace c || c == '\\' || c == '/' ||
                      (ord c >= 0xd800 && ord c <= 0xdfff))

checkNode :: Node -> [String]
checkNode n = map ((nodeId n ++ ": ") ++) $
  ["invalid node id" | not (validKey (nodeId n))] ++
  ["invalid pose" | not (validPose (local n))] ++
  ["invalid dimensions or count" | not (validForm (form n))] ++
  ["invalid colour" | not (colourOk (colour n))] ++
  ["invalid tags" | length (tags n) > 64 || any (not . validKey) (tags n)]

checkTouch :: Touch -> [String]
checkTouch t = [target t ++ ": invalid touch" |
    not (validPoint (offset t) && maybe True colourOk (tint t))]

unique :: String -> (a -> Key) -> [a] -> Either [String] (M.Map Key a)
unique kind key = foldM add M.empty
  where add m x | M.member k m = Left ["duplicate " ++ kind ++ ": " ++ k]
                | otherwise = Right (M.insert k x m)
          where k = key x

compile :: World -> Either [String] Build
compile = build Nothing

rebuild :: Build -> World -> Either [String] Build
rebuild = build . Just

maxParts :: Int
maxParts = 250000

type Acc = (M.Map Key Chunk, [Key], Int)

build :: Maybe Build -> World -> Either [String] Build
build old w = do
  let check = ["seed outside signed 31-bit magnitude" | abs (toInteger (seed w)) > 2147483647]
           ++ ["too many nodes or retouches" | length (nodes w) > 32768 || length (touches w) > maxParts]
           ++ concatMap checkNode (nodes w) ++ concatMap checkTouch (touches w)
  unless (null check) (Left (take 64 check))
  ns <- unique "node" nodeId (nodes w)
  ts <- unique "retouch" target (touches w)
  let edits = M.fromListWith M.union [(root k,M.singleton k t) | (k,t) <- M.toList ts]
  unless (M.null (M.difference edits ns)) $
    Left ["missing retouch owner: " ++ k | k <- M.keys (M.difference edits ns)]
  (cs,fresh,_) <- foldM (visit ns edits S.empty) (M.empty,[],0) (M.keys ns)
  pure (Build w cs (reverse fresh) (Spatial.buildBy bounds (flatten cs)) (stamp w))
  where
    previous = case old of
      Just (Build prev chunks _ _ _) | seed w == seed prev -> chunks
      _ -> M.empty
    visit :: M.Map Key Node -> M.Map Key (M.Map Key Touch) -> S.Set Key -> Acc -> Key -> Either [String] Acc
    visit ns edits chain acc@(seen,_,_) k
      | M.member k seen = Right acc
      | S.member k chain = Left ["cycle through " ++ k]
      | S.size chain >= 256 = Left ["dependency chain exceeds 256 at " ++ k]
      | otherwise = do
          n <- maybe (Left ["missing parent " ++ k]) Right (M.lookup k ns)
          let resolve incoming key = do
                next@(resolved,_,_) <- visit ns edits (S.insert k chain) incoming (root key)
                f <- maybe (Left [k ++ ": missing attachment " ++ key]) Right (frameIn resolved key)
                pure (next,f)
          ((done,fresh,total),frame,recipe) <- case form n of
            LinkedBridge (Anchor start u) (Anchor end v) width -> do
              unless (local n == identity && parent n == Nothing)
                (Left [k ++ ": move either anchor of a linked bridge instead of its derived frame"])
              (first,a) <- resolve acc start
              (second,b) <- resolve first end
              let origin = at a u
                  V3 x h z = minus (at b v) origin
                  lengthXZ = sqrt (x*x+z*z)
                  bridge = Bridge (V3 0 0 0) (V3 0 h lengthXZ) width
              unless (validForm bridge && validPoint (at b v))
                (Left [k ++ ": invalid or coincident bridge endpoints"])
              pure (second,Pose origin (atan2 x z),bridge)
            other -> case parent n of
              Nothing -> pure (acc,local n,other)
              Just key -> do
                (next,f) <- resolve acc key
                pure (next,compose f (local n),other)
          unless (validPose frame) (Left [k ++ ": invalid composed pose"])
          let absoluteNode = n {local=frame,form=recipe}
              changes = M.findWithDefault M.empty k edits
              (raw,keys,known) = case M.lookup k previous of
                Just (Chunk prev ps oldEdits oldVisible) | prev == absoluteNode ->
                  (ps,fresh,if changes == oldEdits then Just oldVisible else Nothing)
                _ -> (expand (seed w) absoluteNode,k:fresh,Nothing)
              count = length (take (maxParts-total+1) raw)
          unless (total + count <= maxParts) (Left [k ++ ": scene exceeds 250000 parts"])
          unless (form n == Group || count > 0) (Left [k ++ ": no geometry generated"])
          visible <- case known of
            Just ps -> pure ps
            Nothing -> do
              base <- unique "generated part" partId raw
              foldM retouch base (M.elems changes)
          pure (M.insert k (Chunk absoluteNode raw changes visible) done,keys,total+count)
    retouch ps t = case M.lookup (target t) ps of
      Nothing -> Left ["unresolved retouch: " ++ target t]
      Just p | hidden t -> Right (M.delete (target t) ps)
             | otherwise -> let nextPose = compose (pose p) (Pose (offset t) 0)
                                next = p {pose=nextPose,paint=maybe (paint p) id (tint t)}
                            in if validPose nextPose then Right (M.insert (target t) next ps)
                               else Left ["invalid retouch pose: " ++ target t]

difference :: Build -> Build -> Delta
difference a b = Delta (M.keys (new M.\\ old)) (M.keys (old M.\\ new))
  [k | (k,(p,q)) <- M.toAscList (M.intersectionWith (,) old new), p /= q]
  where named = M.fromList . map (\p -> (partId p,p)) . parts
        old = named a
        new = named b

-- | An edit list is a single transaction. Resolve references at the end so
-- a deletion can travel with an explicit decision about dependent work.
apply :: Build -> [Edit] -> Either [String] Build
apply b es = do
  let w = source b
      initial = (seed w, M.fromList [(nodeId n,n) | n <- nodes w],
                 M.fromList [(target t,t) | t <- touches w])
  (s,ns,ts) <- foldM step initial es
  rebuild b (World s (ordered nodeId (nodes w) ns) (ordered target (touches w) ts))
  where
    ordered key xs m = [a | x <- xs, Just a <- [M.lookup (key x) m]] ++
                         M.elems (foldr (M.delete . key) m xs)
    step (s,ns,ts) edit = case edit of
      Put n -> pure (s,M.insert (nodeId n) n ns,ts)
      Remove k -> update k (const Nothing)
      Move k p -> update k (\n -> Just n { local=p })
      Repaint k c -> update k (\n -> Just n { colour=c })
      Retouch t -> pure (s,ns,M.insert (target t) t ts)
      Clear k | M.member k ts -> pure (s,ns,M.delete k ts)
              | otherwise -> Left ["no retouch: " ++ k]
      Reseed n -> pure (n,ns,ts)
      where update k f | M.member k ns = pure (s,M.update f k ns,ts)
                       | otherwise = Left ["no node: " ++ k]

-- | Both branches must stand alone and commute as edits to the source.
-- Their joint observations should still be inspected before adopting them.
merge :: Build -> [Edit] -> [Edit] -> Either [String] Build
merge b l r = do
  _ <- apply b l
  _ <- apply b r
  a <- apply b (l ++ r)
  c <- apply b (r ++ l)
  if source a == source c then pure a else Left ["non-commuting edits"]
