{-# LANGUAGE OverloadedStrings #-}

module McpTests (tests) where

import Ametsuchi.Json (J(..), decode, encode)
import Control.Exception (bracket, finally)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as Lines
import Data.List (find)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Mcp (serveOn)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (Handle, SeekMode(AbsoluteSeek), hClose, hFileSize, hSeek, openBinaryTempFile)

tests :: IO ()
tests = do
  modernTools
  legacyHandshake
  malformedFrames

modernTools :: IO ()
modernTools = do
  responses <- exchange
    [ line (modern (Str "early") "ping" [])
    , line (modern (Num 1) "server/discover" [])
    , line (rpc (Num 2) "tools/list" [])
    , line (withVersion "2030-01-01" (Num 3) "server/discover" [])
    , line (modern (Num 4) "tools/list" [])
    , line (modern (Num 5) "tools/list" [("cursor", Str "missing")])
    , line (modern (Num 6) "tools/call" (call "query" queryArguments))
    , line (modern (Str "preview") "tools/call" (call "preview_edits" editArguments))
    , line (modern (Num 7) "tools/call" (call "compare" editArguments))
    , line (modern (Num 8) "tools/call" (call "apply" editArguments))
    , line (modern (Num 9) "tools/call" (call "inspect" [("path", Str "some-file.json")]))
    , line (modern (Num 10) "tools/call" (call "sight" [("from", vector 0 1 0)]))
    , line (modern (Num 11) "tools/call" [("name", Str "probe"), ("arguments", Arr [])])
    , line (modern (Num 12) "resources/read" [("uri", Str "file:///some-file.json")])
    ]
  let answer ident = find ((== Just ident) . field "id") responses
      result ident = answer ident >>= field "result"
      resultField ident key = result ident >>= field key
      errorCode ident = answer ident >>= field "error" >>= field "code"
  equal "response for every request" 14 (length responses)
  equal "modern call before discovery" (Just (Str "complete")) (resultField (Str "early") "resultType")
  equal "discovery version" (Just (Arr [Str "2026-07-28"])) (resultField (Num 1) "supportedVersions")
  equal "discovery identity" (Just (Str "ametsuchi"))
    (resultField (Num 1) "_meta" >>= field "io.modelcontextprotocol/serverInfo" >>= field "name")
  equal "no protocol version inherited from prior requests" (Just (Num (-32602))) (errorCode (Num 2))
  equal "unsupported modern version" (Just (Num (-32022))) (errorCode (Num 3))
  equal "supported versions for retry" (Just (Arr [Str "2026-07-28"]))
    (answer (Num 3) >>= field "error" >>= field "data" >>= field "supported")
  let tools = case resultField (Num 4) "tools" of
        Just (Arr items) -> items
        _ -> []
      names = ["inspect", "query", "probe", "sight", "preview_edits", "compare"]
  equal "public tool catalogue" (map (Just . Str) names) (map (field "name") tools)
  equal "tool schemas are objects" (replicate 6 (Just (Str "object")))
    (map (\tool -> field "inputSchema" tool >>= field "type") tools)
  equal "cursor from another list" (Just (Num (-32602))) (errorCode (Num 5))
  equal "query dispatch and data round-trip" (Just (echo "query" (Obj queryArguments)))
    (resultField (Num 6) "structuredContent")
  equal "preview round-trip" (Just (echo "preview_edits" (Obj editArguments)))
    (resultField (Str "preview") "structuredContent")
  equal "JSON text fallback" (Just (encode (echo "preview_edits" (Obj editArguments))))
    (result (Str "preview") >>= textContent)
  equal "tool failure is a tool result" (Just (Boolean True)) (resultField (Num 7) "isError")
  equal "tool failure message" (Just "This proposal cannot be compiled") (result (Num 7) >>= textContent)
  equal "mutating tool is unavailable" (Just (Num (-32602))) (errorCode (Num 8))
  equal "path argument is rejected" (Just (Boolean True)) (resultField (Num 9) "isError")
  equal "missing coordinates are rejected" (Just (Boolean True)) (resultField (Num 10) "isError")
  equal "arguments must be an object" (Just (Num (-32602))) (errorCode (Num 11))
  equal "arbitrary resources are unavailable" (Just (Num (-32601))) (errorCode (Num 12))
  where
    queryArguments = [("lower", vector (-1) 0 (-1)), ("upper", vector 1 2 1), ("tag", Str "\x5165\x53e3"), ("limit", Num 10)]
    editArguments = [("edits", Arr [Obj [("op", Str "move"), ("id", Str "sign"), ("at", vector 0 2 0)]])]

legacyHandshake :: IO ()
legacyHandshake = do
  responses <- exchange
    [ line (rpc (Num 1) "initialize" params)
    , line (rpc (Num 2) "tools/list" [])
    , "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}\r\n"
    , "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\"params\":{\"requestId\":999}}\n"
    , line (rpc (Num 3) "tools/list" [])
    , line (rpc (Num 4) "tools/call" [("name", Str "inspect")])
    , line (rpc (Num 5) "tools/call" (call "probe" [("at", vector 1 2 3)]))
    , line (rpc (Num 6) "tools/call" (call "sight" [("from", vector 1 2 3), ("to", vector 4 5 6)]))
    ]
  let answer ident = find ((== Just (Num ident)) . field "id") responses
      result ident = answer ident >>= field "result"
  equal "notifications produce no response" 6 (length responses)
  equal "legacy negotiated version" (Just (Str "2025-06-18")) (result 1 >>= field "protocolVersion")
  equal "legacy server info" (Just (Str "ametsuchi")) (result 1 >>= field "serverInfo" >>= field "name")
  equal "legacy calls wait for initialized" (Just (Num (-32602))) (answer 2 >>= field "error" >>= field "code")
  equal "legacy result shape" Nothing (result 3 >>= field "resultType")
  equal "omitted arguments become an empty object" (Just (echo "inspect" (Obj [])))
    (result 4 >>= field "structuredContent")
  equal "probe dispatch" (Just (echo "probe" (Obj [("at", vector 1 2 3)])))
    (result 5 >>= field "structuredContent")
  equal "sight dispatch" (Just (echo "sight" (Obj [("from", vector 1 2 3), ("to", vector 4 5 6)])))
    (result 6 >>= field "structuredContent")
  where
    params = [("protocolVersion", Str "2025-06-18"), ("capabilities", Obj []), ("clientInfo", Obj [("name", Str "test"), ("version", Str "0")])]

malformedFrames :: IO ()
malformedFrames = do
  responses <- exchange
    [ "{\n"
    , "[]\n"
    , line (rpc Null "ping" [])
    , BS.pack [255, 10]
    , "{\"jsonrpc\":\"2.0\",\"id\":1,\"id\":2,\"method\":\"ping\"}\n"
    , BS.replicate (1024 * 1024 + 1) 32 <> "\n"
    , "{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"id\":\"\228\184\150\231\149\140\"}\n"
    ]
  equal "one response per invalid frame and the next request" 7 (length responses)
  equal "invalid frames keep their JSON-RPC errors separate"
    (map (Just . Num) [-32700, -32600, -32600, -32700, -32700, -32600] ++ [Nothing])
    (map (\response -> field "error" response >>= field "code") responses)
  equal "UTF-8 request survives after malformed frames" (Just (Obj []))
    (find ((== Just (Str "\x4e16\x754c")) . field "id") responses >>= field "result")

call :: String -> [(String, J)] -> [(String, J)]
call name arguments = [("name", Str name), ("arguments", Obj arguments)]

rpc :: J -> String -> [(String, J)] -> J
rpc ident method params = Obj [("jsonrpc", Str "2.0"), ("id", ident), ("method", Str method), ("params", Obj params)]

modern :: J -> String -> [(String, J)] -> J
modern = withVersion "2026-07-28"

withVersion :: String -> J -> String -> [(String, J)] -> J
withVersion version ident method params = rpc ident method (("_meta", metadata) : params)
  where metadata = Obj [("io.modelcontextprotocol/protocolVersion", Str version), ("io.modelcontextprotocol/clientCapabilities", Obj [])]

vector :: Double -> Double -> Double -> J
vector x y z = Arr (map Num [x, y, z])

field :: String -> J -> Maybe J
field key (Obj fields) = lookup key fields
field _ _ = Nothing

textContent :: J -> Maybe String
textContent result = case field "content" result of
  Just (Arr [block]) | Just (Str "text") <- field "type" block
                    , Just (Str message) <- field "text" block -> Just message
  _ -> Nothing

echo :: String -> J -> J
echo name arguments = Obj [("tool", Str name), ("arguments", arguments)]

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual = unless (expected == actual)
  (fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual))

line :: J -> BS.ByteString
line = UTF8.encodeUtf8 . T.pack . (++ "\n") . encode

exchange :: [BS.ByteString] -> IO [J]
exchange frames = do
  temporary <- getTemporaryDirectory
  withHandle temporary "mcp-test-input" $ \input ->
    withHandle temporary "mcp-test-output" $ \output -> do
      mapM_ (BS.hPut input) frames
      hSeek input AbsoluteSeek 0
      serveOn input output dispatch
      byteCount <- hFileSize output
      hSeek output AbsoluteSeek 0
      bytes <- BS.hGet output (fromIntegral byteCount)
      traverse (either fail pure . decode . T.unpack . UTF8.decodeUtf8) (Lines.lines bytes)
  where
    dispatch "compare" _ = Left "This proposal cannot be compiled"
    dispatch name arguments = Right (echo name arguments)

withHandle :: FilePath -> String -> (Handle -> IO a) -> IO a
withHandle directory template action = bracket
  (openBinaryTempFile directory template)
  (\(path, handle) -> hClose handle `finally` removeFile path)
  (action . snd)
