module Output (readUtf8, saveNew, review, cliff) where

import Ametsuchi.Types (V3(..))
import Ametsuchi.Compile (Build, source, revision, parts)
import Ametsuchi.Json (J(..), encode)
import Ametsuchi.Codec (partJson, worldJson)
import qualified Ametsuchi.Landform as L
import Control.Exception (bracketOnError)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Paths_ametsuchi (getDataFileName)
import System.Directory (doesFileExist, doesPathExist, listDirectory, removeFile, renameFile)
import System.Environment (getExecutablePath)
import System.IO (hClose, hSetEncoding, hPutStr, openBinaryTempFile, utf8)
import System.FilePath ((</>), takeDirectory, takeFileName, equalFilePath)

readUtf8 :: FilePath -> IO String
readUtf8 path = do
  bytes <- if path == "-" then BS.getContents else BS.readFile path
  case TE.decodeUtf8' bytes of
    Left _ -> fail (path ++ " must be UTF-8")
    Right t -> pure . T.unpack $ maybe t id (T.stripPrefix (T.singleton '\xfeff') t)

-- Write all bytes before installing the result. Inspect directory entries too
-- so that even a dangling symlink is treated as an occupied output name.
saveNew :: FilePath -> String -> IO ()
saveNew path payload = do
  vacant
  bracketOnError (openBinaryTempFile dir ".ametsuchi.tmp")
    (\(p,h) -> hClose h >> removeFile p)
    (\(p,h) -> do
      hSetEncoding h utf8
      hPutStr h payload
      hClose h
      vacant
      renameFile p path)
  where
    dir = takeDirectory path
    vacant = do
      exists <- doesPathExist path
      occupied <- any (equalFilePath (takeFileName path)) <$> listDirectory dir
      when (exists || occupied) (fail ("choose a new output file: " ++ path))

review :: Build -> Maybe Build -> IO String
review a b = do
  base <- takeDirectory <$> getExecutablePath
  let file = "studio" </> "review.html"
      near = base </> file
  packaged <- doesFileExist near
  template <- readUtf8 =<< if packaged then pure near else getDataFileName file
  let packet = Obj (scene a ++ [("alternative",maybe Null (Obj . scene) b)])
      encoded = "JSON.parse(" ++ concatMap escape (encode (Str (encode packet))) ++ ")"
  case T.splitOn (T.pack "__AMETSUCHI_DATA__") (T.pack template) of
    [start,end] -> pure (T.unpack start ++ encoded ++ T.unpack end)
    _ -> fail "missing or ambiguous review template marker"
  where
    scene build = [("world",worldJson (source build)), ("revision",Str (revision build))
                  ,("parts",Arr (map partJson (parts build)))]
    escape '<' = "\\u003c"
    escape '>' = "\\u003e"
    escape '&' = "\\u0026"
    escape '\x2028' = "\\u2028"
    escape '\x2029' = "\\u2029"
    escape c = [c]

cliff :: Either String String
cliff = do
  mesh <- either (Left . show) Right (L.extractClosedMesh L.seaCliffGrid L.seaCliff)
  let vertices = L.meshVertices mesh
      line keyword (V3 x y z) = unwords (keyword : map show [x,y,z])
      link k = show (k+1) ++ "//" ++ show (k+1)
      face (L.Triangle a b c) = unwords ("f" : map link [a,b,c])
  pure (unlines (["o headland"] ++ map (line "v" . L.vertexPosition) vertices
        ++ map (line "vn" . L.vertexNormal) vertices ++ map face (L.meshTriangles mesh)))
