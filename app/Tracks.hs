-- | Replay accepted contacts from one compiled pose onto another.
-- All positions in the input belong to the first pose.
module Tracks (run) where

import Ametsuchi.Codec (parseVec, vecJson)
import Ametsuchi.Compile (Build, part, revision)
import Ametsuchi.Json (J(..))
import qualified Ametsuchi.Placement as P
import qualified Ametsuchi.Trail as T
import Ametsuchi.Types (V3(..))
import Control.Monad (foldM, unless)
import Data.Bifunctor (first)

run :: Build -> Build -> J -> Either String J
run before after (Obj fields) = do
  unless (all ((`elem` ["cell","recovery","at","tolerance","steps"]) . fst) fields)
    (Left "unknown trail field")
  width <- number "cell"
  rate <- number "recovery"
  t <- number "at"
  tol <- number "tolerance"
  unless (tol >= 0 && not (isInfinite tol)) (Left "expected nonnegative tolerance")
  steps <- case lookup "steps" fields of
    Just (Arr xs) -> Right xs
    _ -> Left "expected steps array"
  initial <- first show (T.newTrail width rate)
  trail <- foldM (deposit tol) initial (zip [0::Int ..] steps)
  live <- first show (T.patches t trail)
  pure (Obj [("revision",Str (revision before)),("newRevision",Str (revision after)),
             ("at",Num t),("steps",Num (fromIntegral (length steps))),
             ("patches",Arr (map describe live))])
 where
  number k = case lookup k fields of
    Just (Num n) -> Right n
    _ -> Left ("expected number for " ++ k)
  deposit tol trail (i,raw) = first (("steps[" ++ show i ++ "]: ") ++) $ case raw of
    Arr [Num t,Str actor,Str key,pos,Num amount] -> do
      V3 x y z <- parseVec pos
      surface <- maybe (Left ("expected solid block " ++ show key)) Right (top before key)
      c <- maybe (Left "missed top") Right (T.contact tol surface (x,y,z))
      first show (T.record (T.Step actor t c amount) trail)
    _ -> Left "expected [time,actor,part,[x,y,z],pressure]"
  top world key = P.boxSurface <$> (part world key >>= P.fromPart)
  describe (c,wear) =
    let key = T.contactKey c
        (u,w) = T.localXZ c
        point = case top after key of
          Nothing -> [("position",Null),("reason",Str "missing-solid-block")]
          Just p -> case T.reproject p c of
            Nothing -> [("position",Null),("reason",Str "outside-top")]
            Just (x,y,z) -> [("position",vecJson (V3 x y z))]
    in Obj ([("part",Str key),("local",Arr [Num u,Num w]),("wear",Num wear)] ++ point)
run _ _ _ = Left "expected trail request object"
