module Main (main) where

import Ametsuchi.Types
import Ametsuchi.Audit (auditJson, auditDiffJson)
import Ametsuchi.Compile
import Ametsuchi.Json
import Ametsuchi.Codec
import Ametsuchi.Tools (dispatch, preview, deltaJson)
import qualified Ametsuchi.Export as Export
import qualified Ametsuchi.Field as Field
import Control.Exception (IOException, displayException, try)
import Control.Monad (unless, when)
import Data.List (intercalate)
import qualified Experience
import qualified Mcp
import qualified Tracks
import Output
import System.Environment (getArgs)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import System.Exit (exitFailure)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.Read (readMaybe)

main :: IO ()
main = do
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  result <- try @IOException (getArgs >>= run)
  case result of
    Right () -> pure ()
    Left problem -> do
      writeJson stderr (Obj [("error",Str (displayException problem))])
      exitFailure
  where
    writeJson h = BS.hPut h . TE.encodeUtf8 . T.pack . (++ "\n") . encode

checked :: Either String a -> IO a
checked = either fail pure

validated :: Either [String] a -> IO a
validated = either (fail . intercalate "\n") pure

report :: J -> IO ()
report = putStrLn . encode

readJson :: FilePath -> IO J
readJson file = readUtf8 file >>= checked . decode

scene :: FilePath -> IO Build
scene file = readJson file >>= checked . parseWorld >>= validated . compile

saveWorld :: FilePath -> Build -> IO ()
saveWorld output build = do
  saveNew output (encode (worldJson (source build)) ++ "\n")
  report (Obj [("revision",Str (revision build)),("output",Str output)])

editsFrom :: Bool -> Build -> FilePath -> IO [Edit]
editsFrom required build path = do
  request <- readJson path
  fields <- case request of
    Obj fs -> pure fs
    _ -> fail "expected an object containing edits"
  unless (all ((`elem` ["revision","edits","newRevision","delta","world","before","after"]) . fst) fields)
    (fail "unknown proposal field")
  case lookup "revision" fields of
    Nothing | not required -> pure ()
    Just (Str r) | r == revision build -> pure ()
                 | otherwise -> fail "stale revision: reopen the source and recheck this proposal"
    _ -> fail "expected a matching revision from propose or review"
  es <- case lookup "edits" fields of
    Just (Arr xs) -> mapM (checked . parseEdit) xs
    _ -> fail "expected edits array"
  case lookup "newRevision" fields of
    Nothing -> pure ()
    Just (Str r) -> do
      next <- validated (apply build es)
      when (revision next /= r) (fail "edits changed since preview")
    _ -> fail "newRevision must be a string"
  pure es

number :: String -> IO Double
number s = case readMaybe s of
  Just x | abs x <= 1e9 -> pure x
  _ -> fail ("expected a finite number within +/-1e9: " ++ s)

point :: String -> String -> String -> IO V3
point x y z = V3 <$> number x <*> number y <*> number z

tool :: FilePath -> String -> J -> IO ()
tool path name request = do
  world <- scene path
  checked (dispatch world name request) >>= report

run :: [String] -> IO ()
run args = case args of
  [] -> putStr help
  ["--help"] -> putStr help
  ["help"] -> putStr help
  ["--version"] -> putStrLn "0.2.0.0"
  ("trail":w:request:rest) | length rest <= 1 -> do
    before <- scene w
    config <- readJson request
    after <- case rest of
      [other] -> scene other
      _ -> pure before
    checked (Tracks.run before after config) >>= report
  ["inspect",w] -> tool w "inspect" (Obj [])
  ["inspect",w,k] -> tool w "inspect" (Obj [("id",Str k)])
  ["query",w,path] -> readJson path >>= tool w "query"
  ["probe",w,x,y,z] -> do
    p <- point x y z
    tool w "probe" (Obj [("at",vecJson p)])
  ["sight",w,x,y,z,u,v,t] -> do
    p <- point x y z
    q <- point u v t
    tool w "sight" (Obj [("from",vecJson p),("to",vecJson q)])
  ["propose",w,path] -> do
    b <- scene w
    editsFrom False b path >>= checked . preview b >>= report
  ["apply",w,path,out] -> do
    b <- scene w
    editsFrom True b path >>= validated . apply b >>= saveWorld out
  ["merge",w,left,right,out] -> do
    b <- scene w
    l <- editsFrom True b left
    r <- editsFrom True b right
    validated (merge b l r) >>= saveWorld out
  ["diff",w,other] -> do
    a <- scene w
    b <- scene other
    report (Obj [("revision",Str (revision a)),("newRevision",Str (revision b))
                ,("delta",deltaJson (difference a b))])
  ("review":w:out:rest) | length rest <= 1 -> do
    a <- scene w
    b <- case rest of
      [other] -> Just <$> scene other
      _ -> pure Nothing
    saveNew out (review a b)
  ["mcp","-"] -> fail "MCP needs a world file and reserves stdin for messages"
  ["mcp",w] -> scene w >>= Mcp.serve . dispatch
  "solve":options -> checked (Experience.solve options) >>= report
  ["baseline",out] -> validated (compile Experience.baseline) >>= saveWorld out
  ["witness",n,out] -> do
    i <- maybe (fail "expected a witness index") pure (readMaybe n)
    checked (Experience.witness i) >>= validated . compile >>= saveWorld out
  [command,w,path] | command == "trace" || command == "search" -> do
    b <- scene w
    request <- readJson path
    checked ((if command == "trace" then Experience.trace else Experience.search) b request) >>= report
  ["audit",w,path] -> do
    b <- scene w
    readJson path >>= checked . auditJson b >>= report
  ["audit",w,path,other] -> do
    b <- scene w
    c <- scene other
    readJson path >>= checked . auditDiffJson b c >>= report
  ["wind",w,time,x,y,z] -> do
    b <- scene w
    t <- number time
    p <- point x y z
    let wind = Field.sample (Field.exampleWind (seed (source b))) t p
    report (Obj [("at",vecJson p),("seconds",Num t),("wind",vecJson wind)
                ,("sun",vecJson (Field.sunDirection Field.defaultDayCycle t))])
  ["plan",w,out] -> scene w >>= saveNew out . Export.plan . parts
  ["gltf",w,out] -> scene w >>= saveNew out . Export.gltf 24 . parts
  ["obj",w,out] -> scene w >>= saveNew out . Export.obj 24 . parts
  ["cliff",out] -> checked cliff >>= saveNew out
  _ -> fail ("unknown command or wrong number of arguments\n" ++ help)

help :: String
help = unlines
  [ "Ametsuchi 0.2.0.0 | world authoring in metres, seconds and radians"
  , "  ametsuchi inspect WORLD [ID]"
  , "  ametsuchi query WORLD BOX.json"
  , "  ametsuchi probe WORLD X Y Z"
  , "  ametsuchi audit WORLD REQUEST.json [OTHER]"
  , "  ametsuchi sight WORLD X Y Z X Y Z"
  , "  ametsuchi propose WORLD EDIT.json"
  , "  ametsuchi apply WORLD PROPOSAL.json NEW.json"
  , "  ametsuchi merge WORLD LEFT.json RIGHT.json NEW.json"
  , "  ametsuchi diff WORLD OTHER"
  , "  ametsuchi review WORLD OUT.html [OTHER]"
  , "  ametsuchi mcp WORLD"
  , "  ametsuchi solve [--budget N] [--window START END | --any-window]"
  , "      [--cart clear|blocked|any] [--train TIME X SPEED]"
  , "      [--cart-size WIDTH HEIGHT MARGIN] [--fit DEPTH WIDTH]"
  , "  ametsuchi baseline OUT.json"
  , "  ametsuchi witness N OUT.json"
  , "  ametsuchi trace WORLD REQUEST.json"
  , "  ametsuchi trail WORLD STEPS.json [MOVED_WORLD]"
  , "  ametsuchi search WORLD REQUEST.json"
  , "  ametsuchi wind WORLD SECONDS X Y Z"
  , "  ametsuchi plan WORLD OUT.svg"
  , "  ametsuchi gltf WORLD OUT.gltf"
  , "  ametsuchi obj WORLD OUT.obj"
  , "  ametsuchi cliff OUT.obj"
  , "Use - for a JSON input stream. Save propose output before applying."
  , "A new output file is required. For help see docs/cli.md."
  ]
