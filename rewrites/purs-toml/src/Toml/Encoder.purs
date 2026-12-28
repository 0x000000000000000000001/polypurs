module Toml.Encoder
  ( encode
  , encodeKey
  , encodeBasicString
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Enum (fromEnum)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodePoints as CP
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Toml.Int64 as Int64
import Toml.Value
  ( TomlTable
  , TomlValue(..)
  , formatDate
  , formatLocalDateTime
  , formatOffsetDateTime
  , formatTime
  , formatTomlFloat
  )

unsafeIdx :: forall a. Array a -> Int -> a
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

allSubTables :: Array TomlValue -> Int -> Int -> Boolean
allSubTables elems i n
  | i >= n = true
  | otherwise =
      case unsafeIdx elems i of
        TomlTable _ -> allSubTables elems (i + 1) n
        _ -> false

-- | Encode a TomlTable into canonical TOML v1.0.0 text.
-- | Streams all output lines into a single mutable STArray buffer to avoid repeated
-- | intermediate array filtering and concatenation.
encode :: TomlTable -> String
encode root =
  let
    lines = ST.run do
      out <- STArray.new
      emitTable "" false root out
      STArray.unsafeFreeze out
  in
    if Array.null lines then ""
    else String.joinWith "\n" lines <> "\n"

-- | Unified self-recursive table emitter (`emitHeader = false` for root and array-of-tables
-- | bodies whose `[[...]]` header was already pushed, `true` for standard `[...]` subtables).
emitTable :: forall h. String -> Boolean -> TomlTable -> STArray h String -> ST h Unit
emitTable pathStr emitHeader tbl out = do
  let entries = Map.toUnfoldable tbl :: Array (Tuple String TomlValue)
  let n = Array.length entries
  if n == 0 then
    if emitHeader then do
      _ <- STArray.push ("[" <> pathStr <> "]") out
      pure unit
    else pure unit
  else do
    headerDoneRef <- STRef.new (if emitHeader then 0 else 1)
    hasSubRef <- STRef.new 0
    hasArrRef <- STRef.new 0
    -- 1. Emit direct key = value entries first, tracking if subtables/table-arrays exist.
    ST.for 0 n \i -> do
      let Tuple k v = unsafeIdx entries i
      case v of
        TomlTable _ -> STRef.write 1 hasSubRef
        TomlArray elems ->
          let m = Array.length elems
          in if m > 0 && allSubTables elems 0 m then
               STRef.write 1 hasArrRef
             else do
               hd <- STRef.read headerDoneRef
               _ <-
                 if hd == 0 then do
                   _ <- STArray.push ("[" <> pathStr <> "]") out
                   STRef.write 1 headerDoneRef
                 else
                   STRef.read headerDoneRef
               STArray.push (encodeKey k <> " = " <> encodeInlineValue v) out
        _ -> do
          hd <- STRef.read headerDoneRef
          _ <-
            if hd == 0 then do
              _ <- STArray.push ("[" <> pathStr <> "]") out
              STRef.write 1 headerDoneRef
            else
              STRef.read headerDoneRef
          STArray.push (encodeKey k <> " = " <> encodeInlineValue v) out
    -- 2. Emit nested subtables (only if at least one was observed).
    hasSub <- STRef.read hasSubRef
    if hasSub /= 0 then
      ST.for 0 n \i -> do
        let Tuple k v = unsafeIdx entries i
        case v of
          TomlTable sub -> do
            let subPath = if pathStr == "" then encodeKey k else pathStr <> "." <> encodeKey k
            emitTable subPath true sub out
          _ -> pure unit
    else pure unit
    -- 3. Emit arrays of tables (only if at least one was observed).
    hasArr <- STRef.read hasArrRef
    if hasArr /= 0 then
      ST.for 0 n \i -> do
        let Tuple k v = unsafeIdx entries i
        case v of
          TomlArray elems ->
            let m = Array.length elems
            in if m > 0 && allSubTables elems 0 m then do
                 let arrPath = if pathStr == "" then encodeKey k else pathStr <> "." <> encodeKey k
                 let header = "[[" <> arrPath <> "]]"
                 ST.for 0 m \j ->
                   case unsafeIdx elems j of
                     TomlTable sub -> do
                       _ <- STArray.push header out
                       emitTable arrPath false sub out
                     _ -> pure unit
               else pure unit
          _ -> pure unit
    else pure unit

encodeInlineValue :: TomlValue -> String
encodeInlineValue = case _ of
  TomlString s -> encodeBasicString s
  TomlInt n -> Int64.toString n
  TomlFloat x -> formatTomlFloat x
  TomlBool b -> if b then "true" else "false"
  TomlOffsetDateTime d t o -> formatOffsetDateTime d t o
  TomlLocalDateTime d t -> formatLocalDateTime d t
  TomlLocalDate d -> formatDate d
  TomlLocalTime t -> formatTime t
  TomlArray xs ->
    let len = Array.length xs
    in if len == 0 then "[]"
       else if len == 1 then "[" <> encodeInlineValue (unsafeIdx xs 0) <> "]"
       else
         let parts = ST.run do
               out <- STArray.new
               ST.for 0 len \i ->
                 STArray.push (encodeInlineValue (unsafeIdx xs i)) out
               STArray.unsafeFreeze out
         in "[" <> String.joinWith ", " parts <> "]"
  TomlTable sub ->
    let entries = Map.toUnfoldable sub :: Array (Tuple String TomlValue)
        len = Array.length entries
    in if len == 0 then "{}"
       else
         let parts = ST.run do
               out <- STArray.new
               ST.for 0 len \i -> do
                 let Tuple k v = unsafeIdx entries i
                 STArray.push (encodeKey k <> " = " <> encodeInlineValue v) out
               STArray.unsafeFreeze out
         in "{" <> String.joinWith ", " parts <> "}"

isBareKeyLoop :: String -> Int -> Int -> Boolean
isBareKeyLoop s i len
  | i >= len = true
  | otherwise =
      case SCU.charAt i s of
        Nothing -> false
        Just ch ->
          let c = toCharCode ch
          in if (c >= 0x41 && c <= 0x5A)
               || (c >= 0x61 && c <= 0x7A)
               || (c >= 0x30 && c <= 0x39)
               || c == 0x5F
               || c == 0x2D
             then isBareKeyLoop s (i + 1) len
             else false

-- | Format a TOML key: bare if non-empty ASCII [A-Za-z0-9_-]+, otherwise basic quoted string.
encodeKey :: String -> String
encodeKey k =
  let len = SCU.length k
  in if len > 0 && isBareKeyLoop k 0 len then k
     else encodeBasicString k

-- | O(n) check whether a non-ASCII string contains any character needing TOML escaping.
needsEscapeCps :: Array CP.CodePoint -> Int -> Int -> Boolean
needsEscapeCps cps i n
  | i >= n = false
  | otherwise =
      let c = fromEnum (unsafeIdx cps i)
      in if c < 0x20 || c == 0x22 || c == 0x5C || c == 0x7F then true
         else needsEscapeCps cps (i + 1) n

-- | O(n) escape check: scans ASCII via zero-alloc `SCU.charAt`, switching immediately to
-- | linear `CP.toCodePointArray` upon encountering any non-ASCII code point (>= 0x80) to
-- | avoid O(n^2) UTF-8 code-unit indexing on Rust/Go.
-- | Returns:
-- | - `-1`: string needs zero escaping
-- | - `>= 0`: UTF-16 code unit index of first char needing escaping (all prior chars ASCII)
-- | - `-2`: non-ASCII string needs escaping (use linear CodePoint emitter)
scanEscapeFast :: String -> Int -> Int -> Int
scanEscapeFast s i len
  | i >= len = -1
  | otherwise =
      case SCU.charAt i s of
        Nothing -> -1
        Just ch ->
          let c = toCharCode ch
          in if c < 0x20 || c == 0x22 || c == 0x5C || c == 0x7F then i
             else if c >= 0x80 then
               let cps = CP.toCodePointArray s
               in if needsEscapeCps cps 0 (Array.length cps) then -2 else -1
             else scanEscapeFast s (i + 1) len

escapeCharCode :: Int -> String
escapeCharCode c
  | c == 0x22 = "\\\""
  | c == 0x5C = "\\\\"
  | c == 0x08 = "\\b"
  | c == 0x09 = "\\t"
  | c == 0x0A = "\\n"
  | c == 0x0C = "\\f"
  | c == 0x0D = "\\r"
  | otherwise = "\\u00" <> hexByte c

encodeBasicStringCps :: String -> String
encodeBasicStringCps s =
  let
    cps = CP.toCodePointArray s
    n = Array.length cps
    chunks = ST.run do
      out <- STArray.new
      _ <- STArray.push "\"" out
      segStartRef <- STRef.new 0
      ST.for 0 n \i -> do
        let c = fromEnum (unsafeIdx cps i)
        if c < 0x20 || c == 0x22 || c == 0x5C || c == 0x7F then do
          segStart <- STRef.read segStartRef
          _ <-
            if segStart < i then
              STArray.push (CP.fromCodePointArray (Array.slice segStart i cps)) out
            else
              STRef.read segStartRef
          _ <- STArray.push (escapeCharCode c) out
          STRef.write (i + 1) segStartRef
        else
          STRef.read segStartRef
      segFinal <- STRef.read segStartRef
      _ <-
        if segFinal < n then
          STArray.push (CP.fromCodePointArray (Array.slice segFinal n cps)) out
        else
          STRef.read segStartRef
      _ <- STArray.push "\"" out
      STArray.unsafeFreeze out
  in String.joinWith "" chunks

-- | Format a string as a valid single-line TOML v1.0.0 basic string.
-- | Fast path returns `"\"" <> s <> "\""` in O(n) with zero intermediate arrays when no
-- | escaping is needed (for both ASCII and UTF-8 strings).
encodeBasicString :: String -> String
encodeBasicString s =
  let len = SCU.length s
      status = scanEscapeFast s 0 len
  in if status == -1 then
       "\"" <> s <> "\""
     else if status == -2 then
       encodeBasicStringCps s
     else
       let
         firstEsc = status
         chunks = ST.run do
           out <- STArray.new
           _ <- STArray.push "\"" out
           _ <-
             if firstEsc > 0 then
               STArray.push (SCU.slice 0 firstEsc s) out
             else
               pure 0
           _ <-
             case SCU.charAt firstEsc s of
               Nothing -> pure 0
               Just ch -> STArray.push (escapeCharCode (toCharCode ch)) out
           segStartRef <- STRef.new (firstEsc + 1)
           idxRef <- STRef.new (firstEsc + 1)
           ST.while
             ( do
                 i <- STRef.read idxRef
                 pure (i < len)
             ) do
             i <- STRef.read idxRef
             case SCU.charAt i s of
               Nothing -> STRef.write len idxRef
               Just ch -> do
                 let c = toCharCode ch
                 if c < 0x20 || c == 0x22 || c == 0x5C || c == 0x7F then do
                   segStart <- STRef.read segStartRef
                   _ <-
                     if segStart < i then
                       STArray.push (SCU.slice segStart i s) out
                     else
                       STRef.read segStartRef
                   _ <- STArray.push (escapeCharCode c) out
                   _ <- STRef.write (i + 1) segStartRef
                   STRef.write (i + 1) idxRef
                 else
                   STRef.write (i + 1) idxRef
           segFinal <- STRef.read segStartRef
           _ <-
             if segFinal < len then
               STArray.push (SCU.slice segFinal len s) out
             else
               pure 0
           _ <- STArray.push "\"" out
           STArray.unsafeFreeze out
       in String.joinWith "" chunks

hexDigit :: Int -> String
hexDigit n = case n of
  0 -> "0"
  1 -> "1"
  2 -> "2"
  3 -> "3"
  4 -> "4"
  5 -> "5"
  6 -> "6"
  7 -> "7"
  8 -> "8"
  9 -> "9"
  10 -> "A"
  11 -> "B"
  12 -> "C"
  13 -> "D"
  14 -> "E"
  _ -> "F"

hexByte :: Int -> String
hexByte n = hexDigit (n / 16) <> hexDigit (mod n 16)
