module DesignTests (tests) where

import qualified Ametsuchi.Compile as Compile
import Ametsuchi.Types (Anchor(..))
import Ametsuchi.Design
import Ametsuchi.Route (PathTopology (..), polyline)
import Ametsuchi.Types (Form (..), Node (..), Part (..), Pose (..), Shape (..), Touch (..), Use (..), V3 (..), identity, nodes)
import Control.Monad (unless)

tests :: IO ()
tests = do
  east <- checked (polyline OpenPath [V3 1 0 3, V3 9 0 3])
  let post = Node "post" Nothing (Pose (V3 2 1 0.75) 0.2) (Primitive (Cylinder 0.2 1)) "#395046" Solid ["post"]
      lamp = Node "lantern" (Just "post") (Pose (V3 0 1 0) 0) (Primitive (Ball 0.18)) "#ffe4a4" Scenic ["lamp"]
      template = [post, lamp]
      layout = "garden:west"
      named = Station "x%1" 2
      postKey = "garden%3Awest:x%251:post"
      lampKey = "garden%3Awest:x%251:lantern"
  copies <- checked (placeAlong layout east [named] template)
  case copies of
    [placedPost, placedLamp] -> do
      let Pose (V3 x y z) angle = local placedPost
      assert "the pose interprets X/Y/Z as right, up and forward" (near x 3.75 && near y 1 && near z 1)
      assert "root yaw follows the eastbound path" (near angle (pi / 2 + 0.2))
      assert "IDs escape delimiters and preserve the children's relative poses"
        (nodeId placedPost == postKey && nodeId placedLamp == lampKey &&
         parent placedLamp == Just postKey && local placedLamp == local lamp)
    _ -> fail "expected one plot with two nodes"
  assert "placed IDs remain distinct across namespace and station punctuation"
    (placedId "a:b" "c" "d" /= placedId "a" "b:c" "d" &&
     placedId "abc" "%3A" "d" /= placedId "abc" ":" "d")

  let spanNode = Node "link" Nothing identity
        (LinkedBridge (Anchor "post" (V3 0 0 0)) (Anchor "lantern" (V3 1 1 0)) 0.3)
        "#113355" Solid []
  linked <- checked (placeAlong layout east [named] (spanNode : template))
  _ <- checked (assembleWorld 3 [linked] [])
  case linked of
    link:_ -> assert "internal bridge references are copied per plot"
      (form link == LinkedBridge (Anchor postKey (V3 0 0 0)) (Anchor lampKey (V3 1 1 0)) 0.3)
    _ -> fail "missing link"
  let another = Station "first" 0
  reordered <- checked (placeAlong layout east [another, named] template)
  assert "inserting another named station cannot rename the existing plot"
    (filter ((`elem` [postKey, lampKey]) . nodeId) reordered == copies)

  let bridge = post { nodeId = "bridge", local = identity, form = Bridge (V3 0 0 (-1)) (V3 0 0 1) 1.4 }
      sign = lamp { nodeId = "sign", parent = Just "bridge/plank/0" }
  attachments <- checked (placeAlong "arch" east [Station "four" 4] [bridge, sign])
  attached <- checked (assembleWorld 7 [attachments] [])
  compiled <- checked (Compile.compile attached)
  assert "a child can still attach to a generated part inside its own plot"
    (map parent attachments == [Nothing, Just "arch:four:bridge/plank/0"] &&
     maybe False (const True) (Compile.part compiled "arch:four:sign"))

  row <- checked (regularStations (Spacing 1 2 2))
  longer <- checked (regularStations (Spacing 1 2 3))
  assert "extending a row preserves the ID and distance of each existing station"
    (row == take 2 longer && row == [Station "0" 1, Station "1" 3])
  firstLayout <- checked (placeAlong "avenue" east row template)
  extendedLayout <- checked (placeAlong "avenue" east longer template)
  let touched = placedId "avenue" "1" "lantern"
      dressing = Touch touched (V3 0 0.1 0) (Just "#aaffcc") False
  before <- checked (assembleWorld 7 [firstLayout] [dressing])
  after <- checked (assembleWorld 7 [extendedLayout] [dressing])
  oldBuild <- checked (Compile.compile before)
  newBuild <- checked (Compile.rebuild oldBuild after)
  assert "retouches still address the same part after extending a composed world"
    (fmap paint (Compile.part newBuild touched) == Just "#aaffcc" &&
     Compile.removed (Compile.difference oldBuild newBuild) == [] &&
     Compile.modified (Compile.difference oldBuild newBuild) == [] &&
     length (nodes after) == 6)

  loop <- checked (polyline ClosedPath [V3 0 0 0, V3 0 0 3, V3 4 0 3])
  assert "out-of-range stations cannot pile nodes at an endpoint or loop seam"
    (placeAlong "row" east [Station "end" 9] template == Left (StationOutsidePath "end") &&
     placeAlong "row" loop [Station "seam" 12] template == Left (StationOutsidePath "seam"))
  assert "duplicate and missing template references are reported"
    (placeAlong "row" east [named, named] template == Left (DuplicateStation "x%1") &&
     placeAlong "row" east [named] [lamp] == Left (MissingTemplateParent "lantern" "post"))
  assert "cadence must have a positive step and representably distinct stations"
    (regularStations (Spacing 1 0 4) == Left InvalidSpacing &&
     regularStations (Spacing 1e20 0.1 3) == Left InvalidSpacing)
  assert "a composed world catches ID conflicts between otherwise valid layers"
    (case assembleWorld 7 [copies, copies] [] of
       Left _ -> True
       Right _ -> False)

near :: Double -> Double -> Bool
near a b = abs (a - b) < 1e-8

assert :: String -> Bool -> IO ()
assert message condition = unless condition (fail message)

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure
