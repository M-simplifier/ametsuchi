-- | A small JSON codec for finite numbers and Unicode scalar values.
module Ametsuchi.Json (J(..), encode, decode) where

import Control.Monad (when)
import Data.Char (chr, digitToInt, isHexDigit, ord)
import qualified Data.List as List
import qualified Data.Set as Set
import Numeric (showHex)
import Text.Read (readMaybe)

data J
  = Obj [(String, J)]
  | Arr [J]
  | Str String
  | Num Double
  | Boolean Bool
  | Null
  deriving (Eq, Show)

maxNesting, maxNumberLength, maxExponent :: Int
maxNesting = 128
maxNumberLength = 1024
maxExponent = 4096

-- | Render a JSON value. For round-tripping, object names must be unique,
-- numbers finite, strings scalar Unicode, and containers within 'decode' limits.
encode :: J -> String
encode value = render value ""
  where
    render (Obj fields) = showChar '{' . commaList renderField fields . showChar '}'
    render (Arr values) = showChar '[' . commaList render values . showChar ']'
    render (Str valueText) = quoted valueText
    render (Num number) = renderNumber number
    render (Boolean True) = showString "true"
    render (Boolean False) = showString "false"
    render Null = showString "null"
    renderField (name, item) = quoted name . showChar ':' . render item

commaList :: (a -> ShowS) -> [a] -> ShowS
commaList _ [] = id
commaList renderItem (item:rest) =
  renderItem item . foldr (\next suffix -> showChar ',' . renderItem next . suffix) id rest

renderNumber :: Double -> ShowS
renderNumber number
  | abs number <= 9007199254740991
  , not (isNegativeZero number)
  , (whole, 0) <- properFraction number :: (Integer, Double) = shows whole
  | otherwise = shows number

quoted :: String -> ShowS
quoted value = showChar '"' . foldr (\c suffix -> escape c . suffix) id value . showChar '"'
  where
    escape '"' = showString "\\\""
    escape '\\' = showString "\\\\"
    escape '\b' = showString "\\b"
    escape '\f' = showString "\\f"
    escape '\n' = showString "\\n"
    escape '\r' = showString "\\r"
    escape '\t' = showString "\\t"
    escape c
      | code > 0xFFFF = let (high, low) = (code - 0x10000) `quotRem` 0x400
                        in hexEscape (0xD800 + high) . hexEscape (0xDC00 + low)
      | code < 0x20 || code >= 0x7F || c == '<' = hexEscape code
      | otherwise = showChar c
      where code = ord c
    hexEscape code = let digits = showHex code ""
                     in showString "\\u" . showString (replicate (4 - length digits) '0' ++ digits)

-- The offset counts consumed Char values. Errors report the next character,
-- including one past the end when the input is incomplete.
data Cursor = Cursor
  { cursorOffset :: !Int
  , remaining :: String
  }

type Parsed a = Either String (a, Cursor)

-- | Parse exactly one JSON value. Duplicate property names are rejected after
-- unescaping. Numbers use Double, and nonzero values that round to zero fail.
decode :: String -> Either String J
decode input = do
  (value, rest) <- parseValue 0 (Cursor 0 input)
  case skipSpaces rest of
    Cursor _ [] -> Right value
    cursor -> parseError cursor "unexpected text after the JSON value"

parseError :: Cursor -> String -> Either String a
parseError cursor reason = Left ("At JSON character " ++ show (cursorOffset cursor + 1) ++ ", " ++ reason)

skipSpaces :: Cursor -> Cursor
skipSpaces (Cursor index (c:rest))
  | c == ' ' || c == '\t' || c == '\n' || c == '\r' = skipSpaces (Cursor (index + 1) rest)
skipSpaces cursor = cursor

parseValue :: Int -> Cursor -> Parsed J
parseValue depth input =
  let cursor@(Cursor index rest) = skipSpaces input
      container parser contents
        | depth >= maxNesting = parseError cursor ("more than " ++ show maxNesting ++ " nested JSON containers")
        | otherwise = parser (depth + 1) (Cursor (index + 1) contents)
  in case rest of
    '{':contents -> container parseObject contents
    '[':contents -> container parseArray contents
    '"':_ -> do
      (value, next) <- parseString cursor
      Right (Str value, next)
    't':_ -> parseLiteral "true" (Boolean True) cursor
    'f':_ -> parseLiteral "false" (Boolean False) cursor
    'n':_ -> parseLiteral "null" Null cursor
    c:_ | c == '-' || asciiDigit c -> parseNumber cursor
    _ -> parseError cursor "expected a JSON value"

parseLiteral :: String -> J -> Cursor -> Parsed J
parseLiteral token value cursor@(Cursor index input) =
  case List.stripPrefix token input of
    Just rest -> Right (value, Cursor (index + length token) rest)
    Nothing -> parseError cursor ("expected " ++ token)

parseObject :: Int -> Cursor -> Parsed J
parseObject depth input = case skipSpaces input of
    Cursor index ('}':rest) -> Right (Obj [], Cursor (index + 1) rest)
    cursor -> members Set.empty [] cursor
  where
    members seen fields cursor = do
      (name, afterName) <- parseString cursor
      when (Set.member name seen) (parseError cursor ("duplicate JSON property " ++ show name))
      afterColon <- case skipSpaces afterName of
        Cursor index (':':rest) -> Right (Cursor (index + 1) rest)
        next -> parseError next "expected ':' after the property name"
      (value, afterValue) <- parseValue depth afterColon
      let fields' = (name, value) : fields
      case skipSpaces afterValue of
        Cursor index (',':rest) -> members (Set.insert name seen) fields' (skipSpaces (Cursor (index + 1) rest))
        Cursor index ('}':rest) -> Right (Obj (reverse fields'), Cursor (index + 1) rest)
        next -> parseError next "expected ',' or '}' after the property value"

parseArray :: Int -> Cursor -> Parsed J
parseArray depth input = case skipSpaces input of
    Cursor index (']':rest) -> Right (Arr [], Cursor (index + 1) rest)
    cursor -> items [] cursor
  where
    items values cursor = do
      (value, afterValue) <- parseValue depth cursor
      let values' = value : values
      case skipSpaces afterValue of
        Cursor index (',':rest) -> items values' (Cursor (index + 1) rest)
        Cursor index (']':rest) -> Right (Arr (reverse values'), Cursor (index + 1) rest)
        next -> parseError next "expected ',' or ']' after the array item"

parseString :: Cursor -> Parsed String
parseString (Cursor index ('"':rest)) = characters [] (Cursor (index + 1) rest)
  where
    characters reversed cursor@(Cursor here input) = case input of
      '"':next -> Right (reverse reversed, Cursor (here + 1) next)
      '\\':next -> do
        (c, afterEscape) <- parseEscape (Cursor (here + 1) next)
        characters (c : reversed) afterEscape
      c:next
        | ord c < 0x20 -> parseError cursor "unescaped control character in a string"
        | ord c >= 0xD800 && ord c <= 0xDFFF -> parseError cursor "unpaired Unicode surrogate"
        | otherwise -> characters (c : reversed) (Cursor (here + 1) next)
      [] -> parseError cursor "unterminated string"
parseString cursor = parseError cursor "expected a quoted property name"

parseEscape :: Cursor -> Parsed Char
parseEscape cursor@(Cursor index input) = case input of
  'u':rest -> parseUnicode (Cursor (index + 1) rest)
  c:rest -> case lookup c escapes of
    Just value -> Right (value, Cursor (index + 1) rest)
    Nothing -> parseError cursor "unknown string escape"
  [] -> parseError cursor "incomplete string escape"
  where
    escapes = [('"', '"'), ('\\', '\\'), ('/', '/'), ('b', '\b'), ('f', '\f'), ('n', '\n'), ('r', '\r'), ('t', '\t')]

parseUnicode :: Cursor -> Parsed Char
parseUnicode cursor = do
  (code, next) <- hexQuad cursor
  case code of
    high | high >= 0xD800 && high <= 0xDBFF -> case next of
      Cursor index ('\\':'u':rest) -> do
        let lowStart = Cursor (index + 2) rest
        (low, end) <- hexQuad lowStart
        if low >= 0xDC00 && low <= 0xDFFF
          then Right (chr (0x10000 + (high - 0xD800) * 0x400 + low - 0xDC00), end)
          else parseError lowStart "expected a low Unicode surrogate"
      _ -> parseError next "expected a low Unicode surrogate escape"
    low | low >= 0xDC00 && low <= 0xDFFF -> parseError cursor "unpaired low Unicode surrogate"
    _ -> Right (chr code, next)

hexQuad :: Cursor -> Parsed Int
hexQuad = digits 4 0
  where
    digits :: Int -> Int -> Cursor -> Parsed Int
    digits 0 value cursor = Right (value, cursor)
    digits count value (Cursor index (c:rest))
      | isHexDigit c = digits (count - 1) (value * 16 + digitToInt c) (Cursor (index + 1) rest)
    digits _ _ cursor = parseError cursor "expected a hex digit in a Unicode escape"

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

parseNumber :: Cursor -> Parsed J
parseNumber start@(Cursor startIndex input) = do
  let limit = startIndex + maxNumberLength + 1
      magnitudeStart = case start of
        Cursor index ('-':rest) -> Cursor (index + 1) rest
        _ -> start
  afterInteger <- case magnitudeStart of
    Cursor index ('0':rest) -> case rest of
      c:_ | asciiDigit c -> parseError (Cursor (index + 1) rest) "leading zero in a number"
      _ -> Right (Cursor (index + 1) rest)
    _ -> requireDigits limit "expected an integer part" magnitudeStart
  afterMantissa <- case afterInteger of
    Cursor index ('.':rest) -> requireDigits limit "expected digits after the decimal point" (Cursor (index + 1) rest)
    _ -> Right afterInteger
  let mantissa = take (cursorOffset afterMantissa - startIndex) input
      nonzero = any (\c -> c >= '1' && c <= '9') mantissa
  (exponentMagnitude, end) <- parseExponent limit afterMantissa
  let tokenLength = cursorOffset end - startIndex
  when (tokenLength > maxNumberLength) $
    parseError start ("number literal exceeds " ++ show maxNumberLength ++ " characters")
  if not nonzero
    then let zero = case input of
               '-':_ -> -0.0
               _ -> 0.0
         in Right (Num zero, end)
    else do
      when (exponentMagnitude > maxExponent) (parseError start "number is outside the finite Double range")
      case readMaybe (take tokenLength input) of
        Just value | not (isInfinite value || isNaN value || value == 0) -> Right (Num value, end)
        _ -> parseError start "number is outside the finite Double range"

parseExponent :: Int -> Cursor -> Either String (Int, Cursor)
parseExponent limit cursor = case cursor of
  Cursor index (c:rest) | c == 'e' || c == 'E' -> do
    let digitStart = case rest of
          sign:digits | sign == '+' || sign == '-' -> Cursor (index + 2) digits
          _ -> Cursor (index + 1) rest
    end <- requireDigits limit "expected exponent digits" digitStart
    let digits = take (cursorOffset end - cursorOffset digitStart) (remaining digitStart)
        -- A 1024-character mantissa cannot bring this exponent into range.
        magnitude = List.foldl' (\value digit -> min (maxExponent + 1) (10 * value + ord digit - ord '0')) 0 digits
    Right (magnitude, end)
  _ -> Right (0, cursor)

requireDigits :: Int -> String -> Cursor -> Either String Cursor
requireDigits limit reason cursor = case remaining cursor of
    c:_ | asciiDigit c -> Right (scan cursor)
    _ -> parseError cursor reason
  where
    scan (Cursor index (c:rest))
      | index < limit && asciiDigit c = scan (Cursor (index + 1) rest)
    scan end = end
