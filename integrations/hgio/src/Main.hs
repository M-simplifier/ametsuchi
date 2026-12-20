module Main (main) where

import Ametsuchi.Codec (parseWorld)
import Ametsuchi.Compile (compile, parts)
import Ametsuchi.HGIO.Renderer qualified as Painter
import Ametsuchi.HGIO.Scene
import Ametsuchi.Json (decode)
import Ametsuchi.Types (V3(..))
import Control.Concurrent (threadDelay)
import Control.Exception (bracketOnError, finally)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.Foldable qualified as F
import Data.Maybe (fromMaybe, isJust)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GameIO.Graphics qualified as Graphics
import GameIO.Image (encodePng, rgbaImage)
import GameIO.Platform qualified as Window
import System.Directory (doesPathExist, removeFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (hClose, openBinaryTempFile)
import System.Win32.File (moveFile)
import Text.Read (readMaybe)

data Options = Options
  { sizeOption :: !(Maybe (Int,Int))
  , lookOption :: !Painter.Style
  , waterOption :: !Painter.WaterExtent
  , contactOption :: !Painter.Contact
  , fovOption :: !Float
  , eyeOption :: !(Maybe V3)
  , targetOption :: !(Maybe V3)
  }

defaultOptions :: Options
defaultOptions = Options Nothing Painter.Daylight Painter.AuthoredWater Painter.Broad (44 * pi / 180) Nothing Nothing

usage :: String
usage = unlines
  [ "ametsuchi-hgio still WORLD.json OUT.png [--size WIDTHxHEIGHT] [--look daylight|dusk]"
  , "                     [--sea] [--fov DEGREES] [--eye X Y Z --target X Y Z]"
  , "                     [--contact broad|tight|off]"
  , "ametsuchi-hgio view WORLD.json [--size WIDTHxHEIGHT] [--look daylight|dusk] [--fov DEGREES] [--sea]"
  , "                    [--contact broad|tight|off]"
  , ""
  , "In the viewer, drag or use the arrow keys to orbit. Scroll or use + / - to zoom."
  , "Home resets the view. Esc closes the window."
  ]

main :: IO ()
main = getArgs >>= \arguments -> case arguments of
  [] -> putStr usage
  ["--help"] -> putStr usage
  ["-h"] -> putStr usage
  "still" : input : output : flags -> do
    options <- require "Options" (readOptions defaultOptions flags)
    exists <- doesPathExist output
    when exists (die ("Output already exists. Choose a new path: " ++ output))
    scene <- loadScene input
    let dimensions = fromMaybe (1600,900) (sizeOption options)
        angle = fovOption options
    (eye, target) <- case (eyeOption options, targetOption options) of
      (Nothing, Nothing) -> pure (orbitEye scene dimensions angle defaultOrbit, zero)
      (Just from, Just aim) -> pure (sceneFromWorld scene from, sceneFromWorld scene aim)
      _ -> die "Supply --eye and --target together."
    view <- require "Camera" (camera scene dimensions angle eye target)
    pixels <- Graphics.withOffscreenRenderer $ \renderer -> do
      putStrLn ("Vulkan adapter " ++ Graphics.rendererAdapterName renderer)
      Painter.withPainter renderer scene (lookOption options) (waterOption options) (contactOption options) $ \picture ->
        Painter.photograph picture dimensions view
    writeStill output pixels
    putStrLn ("Saved " ++ output)
  "view" : input : flags -> do
    options <- require "Options" (readOptions defaultOptions flags)
    when (isJust (eyeOption options) || isJust (targetOption options))
      (die "Use --eye and --target with the still command.")
    scene <- loadScene input
    viewer scene options
  _ -> die usage

require :: String -> Either String a -> IO a
require context = either (die . ((context ++ ": ") ++)) pure

loadScene :: FilePath -> IO Scene
loadScene path = do
  bytes <- BS.readFile path
  source <- require path (either (Left . show) Right (TE.decodeUtf8' bytes))
  world <- require path (decode (T.unpack source) >>= parseWorld)
  built <- either (die . unlines . (path :)) pure (compile world)
  require path (prepareScene (parts built))

writeStill :: FilePath -> Graphics.FramePixels -> IO ()
writeStill destination (Graphics.FramePixels width height rgba) = do
  image <- require "PNG" (either (Left . show) Right (rgbaImage width height rgba))
  let stage = openBinaryTempFile (takeDirectory destination) (takeFileName destination)
      cleanup (temp,handle) = hClose handle `finally` removeFile temp
  -- MoveFileW commits within the destination directory and fails if the
  -- destination appeared while the frame was rendering.
  bracketOnError stage cleanup $ \(temp,handle) -> do
    BS.hPut handle (encodePng image)
    hClose handle
    moveFile temp destination

readOptions :: Options -> [String] -> Either String Options
readOptions options arguments = case arguments of
  [] -> Right options
  "--size" : dimensions : rest -> case break (== 'x') dimensions of
    (w, 'x' : h) | Just width <- (readMaybe w :: Maybe Integer)
                 , Just height <- (readMaybe h :: Maybe Integer)
                 , all (\n -> n >= 64 && n <= 4096) [width,height] ->
      readOptions options {sizeOption = Just (fromInteger width,fromInteger height)} rest
    _ -> Left "Use --size WIDTHxHEIGHT with each dimension from 64 to 4096."
  "--look" : look : rest -> case look of
    "daylight" -> readOptions options {lookOption = Painter.Daylight} rest
    "dusk" -> readOptions options {lookOption = Painter.Dusk} rest
    _ -> Left "Use --look daylight or --look dusk."
  "--contact" : choice : rest -> case choice of
    "broad" -> readOptions options {contactOption = Painter.Broad} rest
    "tight" -> readOptions options {contactOption = Painter.Tight} rest
    "off" -> readOptions options {contactOption = Painter.Off} rest
    _ -> Left "Use --contact broad, --contact tight or --contact off."
  "--sea" : rest -> readOptions options {waterOption = Painter.SeaHorizon} rest
  "--fov" : angle : rest -> case readMaybe angle of
    Just degrees | degrees >= 16 && degrees <= 100 ->
      readOptions options {fovOption = degrees * pi / 180} rest
    _ -> Left "Use a vertical field of view from 16 to 100 degrees."
  "--eye" : x : y : z : rest -> do
    point <- readPoint [x,y,z]
    readOptions options {eyeOption = Just point} rest
  "--target" : x : y : z : rest -> do
    point <- readPoint [x,y,z]
    readOptions options {targetOption = Just point} rest
  name : _ -> Left ("Unknown or incomplete option " ++ show name ++ ". See --help.")
  where
    readPoint fields = case traverse readMaybe fields of
      Just [x,y,z] | all (\n -> not (isNaN n || isInfinite n)) [x,y,z] -> Right (V3 x y z)
      _ -> Left "Use three finite coordinates for --eye or --target."

data ViewState = ViewState !Orbit !(Maybe (Int,Int)) !Bool

viewer :: Scene -> Options -> IO ()
viewer scene options = Window.withDeferredWindow settings $ \window ->
  Graphics.withRenderer window $ \renderer ->
    Painter.withPainter renderer scene (lookOption options) (waterOption options) (contactOption options) $ \picture -> do
      Window.showWindow window
      draw window picture Nothing (ViewState defaultOrbit Nothing False)
  where
    (w,h) = fromMaybe (1152,720) (sizeOption options)
    settings = Window.WindowConfig
      "Ametsuchi | Drag to orbit | Scroll to zoom | Home to reset | Esc to close" w h
    angle = fovOption options
    draw window picture previous current = do
      events <- Window.pollWindowEvents window
      let ViewState orbit drag finished = F.foldl' arrange current events
      unless finished $ do
        captured <- Window.windowPointerCaptured window
        when (captured /= isJust drag) (Window.setPointerCapture window (isJust drag))
        active <- Window.windowPointerCaptured window
        let next = ViewState orbit (if active then drag else Nothing) finished
        size@(width,height) <- Window.windowFramebufferSize window
        if width == 0 || height == 0 then do
          threadDelay 24000
          draw window picture Nothing next
        else if previous == Just (size,orbit) then do
          threadDelay 10000
          draw window picture previous next
        else do
          let eye = orbitEye scene size angle orbit
          view <- require "Camera" (camera scene size angle eye zero)
          status <- Painter.present picture size view
          if status == Graphics.FramePresented
            then draw window picture (Just (size,orbit)) next
            else threadDelay 12000 >> draw window picture Nothing next

arrange :: ViewState -> Window.WindowEvent -> ViewState
arrange state@(ViewState orbit drag finished) event = case event of
  Window.CloseRequested -> ViewState orbit Nothing True
  Window.WindowFocusChanged False -> ViewState orbit Nothing finished
  Window.WindowPointerCaptureLost -> ViewState orbit Nothing finished
  Window.WindowPointerButton Window.PointerLeft down x y ->
    ViewState orbit (if down then Just (x,y) else Nothing) finished
  Window.WindowPointerMoved x y | Just (px,py) <- drag ->
    ViewState (moveOrbit (0.008 * fromIntegral (px - x)) (0.008 * fromIntegral (y - py)) orbit)
              (Just (x,y)) finished
  Window.WindowPointerWheel _ dy _ _ -> change (zoomOrbit (-0.0014 * fromIntegral dy) orbit)
  Window.WindowKeyChanged key | Window.keyDown key -> case Window.keyVirtual key of
    0x1b -> ViewState orbit Nothing True
    0x24 -> change defaultOrbit
    0x25 -> change (moveOrbit (-0.06) 0 orbit)
    0x26 -> change (moveOrbit 0 0.06 orbit)
    0x27 -> change (moveOrbit 0.06 0 orbit)
    0x28 -> change (moveOrbit 0 (-0.06) orbit)
    0x6b -> change (zoomOrbit (-0.1) orbit)
    0xbb -> change (zoomOrbit (-0.1) orbit)
    0x6d -> change (zoomOrbit 0.1 orbit)
    0xbd -> change (zoomOrbit 0.1 orbit)
    _ -> state
  _ -> state
  where
    change next = ViewState next drag finished
