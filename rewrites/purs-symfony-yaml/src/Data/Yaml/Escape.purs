module Data.Yaml.Escape
  ( parseDoubleQuoted
  , parseSingleQuoted
  , escapeDoubleQuoted
  , foldMultilineSegments
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int as Int
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.Yaml.Types (SourcePos, YamlError(..))
import Partial.Unsafe (unsafePartial)

type QuotedResult =
  { value :: String
  , nextPos :: Int
  , nextLine :: Int
  , nextCol :: Int
  }

type Chunk =
  { text :: String
  , isRaw :: Boolean
  }

type QuotedLoopState =
  { i :: Int
  , ln :: Int
  , cl :: Int
  , chunks :: List Chunk
  }

joinChunks :: List Chunk -> String
joinChunks revChunks =
  String.joinWith "" (map _.text (Array.fromFoldable (List.reverse revChunks)))

-- | Parse a double-quoted YAML 1.2 string starting at the opening '"' at `startPos`.
-- | Uses tailRec for O(1) stack space on inputs with thousands of escapes or lines.
parseDoubleQuoted :: Array CP.CodePoint -> Int -> Int -> Int -> Int -> Either YamlError QuotedResult
parseDoubleQuoted cps len startPos startLine startCol =
  tailRec go { i: startPos + 1, ln: startLine, cl: startCol + 1, chunks: Nil }
  where
  go :: QuotedLoopState -> Step QuotedLoopState (Either YamlError QuotedResult)
  go { i, ln, cl, chunks } =
    if i >= len then
      Done (Left (YamlError { pos: { line: startLine, column: startCol }, message: "Unterminated double-quoted string" }))
    else
      let
        c = codeAt cps i
      in
        if c == 0x22 then
          Done (Right { value: joinChunks chunks, nextPos: i + 1, nextLine: ln, nextCol: cl + 1 })
        else if c == 0x5C then
          stepEscape (i + 1) ln (cl + 1) chunks
        else if c == 0x0A then
          let
            trimmed = trimTrailingRawWhitespace chunks
          in
            case scanLineBreakFold cps len i ln of
              Left err -> Done (Left err)
              Right foldInfo ->
                let
                  foldedStr =
                    if foldInfo.emptyLines == 0 then " "
                    else repeatStr foldInfo.emptyLines "\n"
                in
                  Loop
                    { i: foldInfo.nextPos
                    , ln: foldInfo.nextLine
                    , cl: foldInfo.nextCol
                    , chunks: Cons { text: foldedStr, isRaw: false } trimmed
                    }
        else
          let
            runEnd = scanDoubleRun cps len i
            sliceStr = CP.fromCodePointArray (Array.slice i runEnd cps)
            runLen = runEnd - i
          in
            Loop { i: runEnd, ln, cl: cl + runLen, chunks: Cons { text: sliceStr, isRaw: true } chunks }

  pushEsc :: String -> List Chunk -> List Chunk
  pushEsc s chunks = Cons { text: s, isRaw: false } chunks

  stepEscape :: Int -> Int -> Int -> List Chunk -> Step QuotedLoopState (Either YamlError QuotedResult)
  stepEscape i ln cl chunks
    | i >= len =
        Done (Left (YamlError { pos: { line: ln, column: cl }, message: "Unterminated escape sequence in double-quoted string" }))
    | otherwise =
        let
          c = codeAt cps i
          errPos = { line: ln, column: cl - 1 }
        in
          case c of
            0x0A ->
              -- YAML 1.2 section 7.3.1 [112] s-double-escaped:
              -- Preserve spaces before '\', discard the escaped newline,
              -- fold any subsequent empty lines into '\n' each, and strip
              -- leading spaces/tabs on the continuation line.
              case scanLineBreakFold cps len i ln of
                Left err -> Done (Left err)
                Right foldInfo ->
                  let
                    chunks' =
                      if foldInfo.emptyLines == 0 then
                        pushEsc "" chunks
                      else
                        pushEsc (repeatStr foldInfo.emptyLines "\n") chunks
                  in
                    Loop
                      { i: foldInfo.nextPos
                      , ln: foldInfo.nextLine
                      , cl: foldInfo.nextCol
                      , chunks: chunks'
                      }
            0x30 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x00) chunks }
            0x61 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x07) chunks }
            0x62 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x08) chunks }
            0x74 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc "\t" chunks }
            0x09 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc "\t" chunks }
            0x6E -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc "\n" chunks }
            0x76 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x0B) chunks }
            0x66 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x0C) chunks }
            0x72 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc "\r" chunks }
            0x65 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x1B) chunks }
            0x20 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc " " chunks }
            0x22 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc "\"" chunks }
            0x2F -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc "/" chunks }
            0x5C -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc "\\" chunks }
            0x4E -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x85) chunks }
            0x5F -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0xA0) chunks }
            0x4C -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x2028) chunks }
            0x50 -> Loop { i: i + 1, ln, cl: cl + 1, chunks: pushEsc (cpStr 0x2029) chunks }
            0x78 -> stepHexEscape errPos 2 (i + 1) ln (cl + 1) chunks
            0x75 -> stepUnicodeEscape errPos 4 (i + 1) ln (cl + 1) chunks
            0x55 -> stepUnicodeEscape errPos 8 (i + 1) ln (cl + 1) chunks
            _ ->
              Done (Left (YamlError
                { pos: errPos
                , message: "Invalid escape sequence '\\" <> cpStr c <> "' in double-quoted string"
                }))

  stepHexEscape :: SourcePos -> Int -> Int -> Int -> Int -> List Chunk -> Step QuotedLoopState (Either YamlError QuotedResult)
  stepHexEscape errPos count i ln cl chunks =
    case parseHexDigits cps len i count of
      Nothing ->
        Done (Left (YamlError { pos: errPos, message: "Invalid \\x hex escape (expected " <> show count <> " hex digits)" }))
      Just code ->
        Loop { i: i + count, ln, cl: cl + count, chunks: pushEsc (cpStr code) chunks }

  stepUnicodeEscape :: SourcePos -> Int -> Int -> Int -> Int -> List Chunk -> Step QuotedLoopState (Either YamlError QuotedResult)
  stepUnicodeEscape errPos count i ln cl chunks =
    case parseHexDigits cps len i count of
      Nothing ->
        Done (Left (YamlError { pos: errPos, message: "Invalid Unicode escape (expected " <> show count <> " hex digits)" }))
      Just code ->
        if count == 4 && code >= 0xD800 && code <= 0xDBFF then
          if i + 4 + 6 <= len && codeAt cps (i + 4) == 0x5C && codeAt cps (i + 5) == 0x75 then
            case parseHexDigits cps len (i + 6) 4 of
              Just low | low >= 0xDC00 && low <= 0xDFFF ->
                let combined = 0x10000 + ((code - 0xD800) * 0x400) + (low - 0xDC00)
                in Loop { i: i + 10, ln, cl: cl + 10, chunks: pushEsc (cpStr combined) chunks }
              _ ->
                Done (Left (YamlError { pos: errPos, message: "Invalid UTF-16 surrogate pair in double-quoted string" }))
          else
            Done (Left (YamlError { pos: errPos, message: "Unpaired high surrogate in Unicode escape" }))
        else if code < 0 || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF) then
          Done (Left (YamlError { pos: errPos, message: "Unicode escape out of valid scalar range" }))
        else
          Loop { i: i + count, ln, cl: cl + count, chunks: pushEsc (cpStr code) chunks }

-- | Parse a single-quoted YAML 1.2 string starting at the opening '\'' at `startPos`.
-- | Uses tailRec for O(1) stack space on inputs with thousands of escaped quotes or lines.
parseSingleQuoted :: Array CP.CodePoint -> Int -> Int -> Int -> Int -> Either YamlError QuotedResult
parseSingleQuoted cps len startPos startLine startCol =
  tailRec go { i: startPos + 1, ln: startLine, cl: startCol + 1, chunks: Nil }
  where
  go :: QuotedLoopState -> Step QuotedLoopState (Either YamlError QuotedResult)
  go { i, ln, cl, chunks } =
    if i >= len then
      Done (Left (YamlError { pos: { line: startLine, column: startCol }, message: "Unterminated single-quoted string" }))
    else
      let
        c = codeAt cps i
      in
        if c == 0x27 then
          if i + 1 < len && codeAt cps (i + 1) == 0x27 then
            Loop { i: i + 2, ln, cl: cl + 2, chunks: Cons { text: "'", isRaw: false } chunks }
          else
            Done (Right { value: joinChunks chunks, nextPos: i + 1, nextLine: ln, nextCol: cl + 1 })
        else if c == 0x0A then
          let
            trimmed = trimTrailingRawWhitespace chunks
          in
            case scanLineBreakFold cps len i ln of
              Left err -> Done (Left err)
              Right foldInfo ->
                let
                  foldedStr =
                    if foldInfo.emptyLines == 0 then " "
                    else repeatStr foldInfo.emptyLines "\n"
                in
                  Loop
                    { i: foldInfo.nextPos
                    , ln: foldInfo.nextLine
                    , cl: foldInfo.nextCol
                    , chunks: Cons { text: foldedStr, isRaw: false } trimmed
                    }
        else
          let
            runEnd = scanSingleRun cps len i
            sliceStr = CP.fromCodePointArray (Array.slice i runEnd cps)
            runLen = runEnd - i
          in
            Loop { i: runEnd, ln, cl: cl + runLen, chunks: Cons { text: sliceStr, isRaw: true } chunks }

-- | Fold raw multiline plain scalar segments (where "" represents an empty line).
foldMultilineSegments :: Array String -> String
foldMultilineSegments segs =
  let
    len = Array.length segs
  in
    if len == 0 then ""
    else
      ST.run do
        arr <- STArray.new
        emptyRef <- STRef.new 0
        prevRef <- STRef.new false
        ST.for 0 len \i ->
          case Array.index segs i of
            Nothing -> pure unit
            Just seg ->
              if seg == "" then
                void (STRef.modify (_ + 1) emptyRef)
              else do
                hasPrev <- STRef.read prevRef
                when hasPrev do
                  ec <- STRef.read emptyRef
                  if ec == 0 then void (STArray.push " " arr)
                  else void (STArray.push (repeatStr ec "\n") arr)
                _ <- STArray.push seg arr
                _ <- STRef.write 0 emptyRef
                void (STRef.write true prevRef)
        res <- STArray.unsafeFreeze arr
        pure (String.joinWith "" res)

-- | Escape a string as a valid YAML 1.2 double-quoted scalar.
-- | Scans UTF-16 code units and slices contiguous safe runs to minimize allocations.
escapeDoubleQuoted :: String -> String
escapeDoubleQuoted s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      arr <- STArray.new
      _ <- STArray.push "\"" arr
      runStartRef <- STRef.new 0
      ST.for 0 len \i -> do
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        case escapeYamlCharCode c of
          Nothing -> pure unit
          Just esc -> do
            rs <- STRef.read runStartRef
            when (i > rs) (void (STArray.push (CU.slice rs i s) arr))
            _ <- STArray.push esc arr
            void (STRef.write (i + 1) runStartRef)
      rs <- STRef.read runStartRef
      when (len > rs) (void (STArray.push (if rs == 0 then s else CU.slice rs len s) arr))
      _ <- STArray.push "\"" arr
      parts <- STArray.unsafeFreeze arr
      pure (String.joinWith "" parts)

escapeYamlCharCode :: Int -> Maybe String
escapeYamlCharCode c
  | c == 0x22 = Just "\\\""
  | c == 0x5C = Just "\\\\"
  | c == 0x00 = Just "\\0"
  | c == 0x07 = Just "\\a"
  | c == 0x08 = Just "\\b"
  | c == 0x09 = Just "\\t"
  | c == 0x0A = Just "\\n"
  | c == 0x0B = Just "\\v"
  | c == 0x0C = Just "\\f"
  | c == 0x0D = Just "\\r"
  | c == 0x1B = Just "\\e"
  | c == 0x85 = Just "\\N"
  | c == 0xA0 = Just "\\_"
  | c == 0x2028 = Just "\\L"
  | c == 0x2029 = Just "\\P"
  | c == 0xFEFF = Just "\\uFEFF"
  | c < 0x20 || (c >= 0x7F && c <= 0x9F) = Just ("\\x" <> padHex 2 c)
  | otherwise = Nothing

-- Helpers

scanDoubleRun :: Array CP.CodePoint -> Int -> Int -> Int
scanDoubleRun cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise =
        let c = codeAt cps i
        in if c == 0x22 || c == 0x5C || c == 0x0A then Done i else Loop (i + 1)

scanSingleRun :: Array CP.CodePoint -> Int -> Int -> Int
scanSingleRun cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise =
        let c = codeAt cps i
        in if c == 0x27 || c == 0x0A then Done i else Loop (i + 1)

isDocMarkerAt :: Array CP.CodePoint -> Int -> Int -> Boolean
isDocMarkerAt cps len i =
  i + 3 <= len
    && ( (codeAt cps i == 0x2D && codeAt cps (i + 1) == 0x2D && codeAt cps (i + 2) == 0x2D)
         || (codeAt cps i == 0x2E && codeAt cps (i + 1) == 0x2E && codeAt cps (i + 2) == 0x2E)
       )
    && (i + 3 >= len || isWsOrNl (codeAt cps (i + 3)))
  where
  isWsOrNl c = c == 0x20 || c == 0x09 || c == 0x0A

scanLineBreakFold
  :: Array CP.CodePoint
  -> Int
  -> Int
  -> Int
  -> Either YamlError { nextPos :: Int, nextLine :: Int, nextCol :: Int, emptyLines :: Int }
scanLineBreakFold cps len nlPos ln =
  tailRec go { i: nlPos + 1, curLn: ln + 1, emptyCount: 0 }
  where
  go { i, curLn, emptyCount } =
    if isDocMarkerAt cps len i then
      Done (Left (YamlError { pos: { line: curLn, column: 1 }, message: "Unexpected document marker inside quoted string" }))
    else
      let
        ws = skipSpacesAndTabs cps len i curLn 1
      in
        if ws.pos < len && codeAt cps ws.pos == 0x0A then
          Loop { i: ws.pos + 1, curLn: ws.line + 1, emptyCount: emptyCount + 1 }
        else
          Done (Right { nextPos: ws.pos, nextLine: ws.line, nextCol: ws.col, emptyLines: emptyCount })

skipSpacesAndTabs :: Array CP.CodePoint -> Int -> Int -> Int -> Int -> { pos :: Int, line :: Int, col :: Int }
skipSpacesAndTabs cps len startPos ln startCol = tailRec go { i: startPos, cl: startCol }
  where
  go { i, cl }
    | i >= len = Done { pos: i, line: ln, col: cl }
    | otherwise =
        let c = codeAt cps i
        in if c == 0x20 || c == 0x09 then Loop { i: i + 1, cl: cl + 1 } else Done { pos: i, line: ln, col: cl }

trimTrailingRawWhitespace :: List Chunk -> List Chunk
trimTrailingRawWhitespace = case _ of
  Nil -> Nil
  Cons top rest ->
    if top.isRaw then
      let trimmed = trimRightSpaces top.text
      in Cons { text: trimmed, isRaw: true } rest
    else
      Cons top rest

trimRightSpaces :: String -> String
trimRightSpaces s =
  let
    len = CU.length s
  in
    if len == 0 then s
    else case CU.charAt (len - 1) s of
      Just c | c /= ' ' && c /= '\t' -> s
      _ ->
        let
          cs = CU.toCharArray s
          end = tailRec go (Array.length cs - 1)
          go i
            | i < 0 = Done 0
            | otherwise =
                let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
                in if c == 0x20 || c == 0x09 then Loop (i - 1) else Done (i + 1)
        in
          if end == Array.length cs then s
          else CU.slice 0 end s

-- | Parse exactly `count` hex digits, saturating above 0x10FFFF to 0x110000
-- | so 8-digit escapes like \U80000000..\UFFFFFFFF never overflow signed 32-bit Int.
parseHexDigits :: Array CP.CodePoint -> Int -> Int -> Int -> Maybe Int
parseHexDigits cps len start count =
  if start + count > len then Nothing
  else tailRec go { k: 0, acc: 0 }
  where
  go { k, acc }
    | k >= count = Done (Just acc)
    | otherwise =
        case hexDigit (codeAt cps (start + k)) of
          Nothing -> Done Nothing
          Just d ->
            let nextAcc = if acc > 0x10FFFF then 0x110000 else acc * 16 + d
            in Loop { k: k + 1, acc: nextAcc }

hexDigit :: Int -> Maybe Int
hexDigit c
  | c >= 0x30 && c <= 0x39 = Just (c - 0x30)
  | c >= 0x61 && c <= 0x66 = Just (c - 0x61 + 10)
  | c >= 0x41 && c <= 0x46 = Just (c - 0x41 + 10)
  | otherwise = Nothing

cpStr :: Int -> String
cpStr code = case toEnum code of
  Just cp -> CP.singleton cp
  Nothing -> ""

padHex :: Int -> Int -> String
padHex width n =
  let
    h = Int.toStringAs Int.hexadecimal n
    deficit = width - CU.length h
  in
    if deficit <= 0 then h else repeatStr deficit "0" <> h

repeatStr :: Int -> String -> String
repeatStr n s
  | n <= 0 = ""
  | otherwise =
      ST.run do
        arr <- STArray.new
        ST.for 0 n \_ -> void (STArray.push s arr)
        parts <- STArray.unsafeFreeze arr
        pure (String.joinWith "" parts)

codeAt :: Array CP.CodePoint -> Int -> Int
codeAt cps i =
  if i >= 0 && i < Array.length cps then
    fromEnum (unsafePartial (Array.unsafeIndex cps i))
  else
    -1
