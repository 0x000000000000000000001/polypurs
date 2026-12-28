module Data.Yaml.Dumper
  ( dump
  , dumpWith
  , dumpDocuments
  , dumpDocumentsWith
  , dumpInline
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Data.Yaml.Escape (escapeDoubleQuoted)
import Data.Yaml.Scalar (isSpecialPlainString)
import Data.Yaml.Types (DumpOptions, YamlValue(..), defaultDumpOptions, formatDate, formatFloat)
import Partial.Unsafe (unsafePartial)

-- | Dump a YamlValue to a YAML 1.2 string with default options.
dump :: YamlValue -> String
dump = dumpWith defaultDumpOptions

-- | Dump a YamlValue using Symfony-style parameters: inline depth and indent spaces.
dumpWith :: DumpOptions -> YamlValue -> String
dumpWith opts val =
  let
    safeOpts = opts { indent = max 1 opts.indent }
  in
    ST.run do
      out <- STArray.new
      dumpBlockInto out safeOpts 0 true val
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

-- | Dump a multi-document stream separated by "---\n".
dumpDocuments :: Array YamlValue -> String
dumpDocuments = dumpDocumentsWith defaultDumpOptions

dumpDocumentsWith :: DumpOptions -> Array YamlValue -> String
dumpDocumentsWith opts docs =
  let
    len = Array.length docs
    safeOpts = opts { indent = max 1 opts.indent }
  in
    if len == 0 then ""
    else
      ST.run do
        out <- STArray.new
        ST.for 0 len \i -> do
          when (i > 0) (void (STArray.push "\n" out))
          _ <- STArray.push "---\n" out
          dumpBlockInto out safeOpts 0 (i == len - 1) (unsafePartial (Array.unsafeIndex docs i))
        parts <- STArray.unsafeFreeze out
        pure (String.joinWith "" parts)

-- | Dump any YamlValue in single-line flow style.
dumpInline :: YamlValue -> String
dumpInline val =
  ST.run do
    out <- STArray.new
    dumpInlineInto out val
    parts <- STArray.unsafeFreeze out
    pure (String.joinWith "" parts)

dumpInlineInto :: forall r. STArray r String -> YamlValue -> ST r Unit
dumpInlineInto out = case _ of
  YNull -> void (STArray.push "null" out)
  YBool true -> void (STArray.push "true" out)
  YBool false -> void (STArray.push "false" out)
  YInt n -> void (STArray.push (show n) out)
  YFloat x -> void (STArray.push (formatFloat x) out)
  YString s -> void (STArray.push (dumpFlowString s) out)
  YDate d -> void (STArray.push (formatDate d) out)
  YSeq xs -> do
    _ <- STArray.push "[" out
    let len = Array.length xs
    ST.for 0 len \i -> do
      when (i > 0) (void (STArray.push ", " out))
      dumpInlineInto out (unsafePartial (Array.unsafeIndex xs i))
    void (STArray.push "]" out)
  YMap pairs -> do
    _ <- STArray.push "{" out
    let len = Array.length pairs
    ST.for 0 len \i -> do
      when (i > 0) (void (STArray.push ", " out))
      let Tuple k v = unsafePartial (Array.unsafeIndex pairs i)
      dumpInlineKeyInto out k
      _ <- STArray.push ": " out
      dumpInlineInto out v
    void (STArray.push "}" out)
  YTagged tag val -> do
    _ <- STArray.push (formatTagPrefix tag) out
    _ <- STArray.push " " out
    dumpInlineInto out val

dumpBlockInto :: forall r. STArray r String -> DumpOptions -> Int -> Boolean -> YamlValue -> ST r Unit
dumpBlockInto out opts depth atEof val
  | depth >= opts.inlineLevel = dumpInlineInto out val
  | otherwise = case val of
      YNull -> void (STArray.push "null" out)
      YBool true -> void (STArray.push "true" out)
      YBool false -> void (STArray.push "false" out)
      YInt n -> void (STArray.push (show n) out)
      YFloat x -> void (STArray.push (formatFloat x) out)
      YDate d -> void (STArray.push (formatDate d) out)
      YString s -> dumpBlockStringInto out opts depth atEof s
      YSeq xs ->
        if Array.null xs then void (STArray.push "[]" out)
        else dumpBlockSeqInto out opts depth atEof xs
      YMap pairs ->
        if Array.null pairs then void (STArray.push "{}" out)
        else dumpBlockMapInto out opts depth atEof pairs
      YTagged tag inner ->
        dumpTaggedBlockInto out opts depth atEof tag inner

dumpTaggedBlockInto :: forall r. STArray r String -> DumpOptions -> Int -> Boolean -> String -> YamlValue -> ST r Unit
dumpTaggedBlockInto out opts depth atEof tag inner = do
  _ <- STArray.push (formatTagPrefix tag) out
  case inner of
    YSeq xs | not (Array.null xs) && depth < opts.inlineLevel -> do
      _ <- STArray.push "\n" out
      dumpBlockSeqInto out opts (depth + 1) atEof xs
    YMap pairs | not (Array.null pairs) && depth < opts.inlineLevel -> do
      _ <- STArray.push "\n" out
      dumpBlockMapInto out opts (depth + 1) atEof pairs
    YString s | opts.useLiteralBlocks && canDumpLiteralBlock opts s -> do
      _ <- STArray.push " " out
      dumpLiteralBlockInto out opts depth atEof s
    _ -> do
      _ <- STArray.push " " out
      dumpInlineInto out inner

dumpBlockSeqInto :: forall r. STArray r String -> DumpOptions -> Int -> Boolean -> Array YamlValue -> ST r Unit
dumpBlockSeqInto out opts depth atEof xs = do
  let pad = spaces (depth * opts.indent)
  let itemIndent = depth + 1
  let len = Array.length xs
  let lastIdx = len - 1
  ST.for 0 len \i -> do
    when (i > 0) (void (STArray.push "\n" out))
    let item = unsafePartial (Array.unsafeIndex xs i)
    let itemAtEof = atEof && i == lastIdx
    when (pad /= "") (void (STArray.push pad out))
    if itemIndent >= opts.inlineLevel then do
      _ <- STArray.push "- " out
      dumpInlineInto out item
    else case item of
      YSeq ys | not (Array.null ys) -> do
        _ <- STArray.push "-\n" out
        dumpBlockSeqInto out opts itemIndent itemAtEof ys
      YMap pairs | not (Array.null pairs) -> do
        _ <- STArray.push "-\n" out
        dumpBlockMapInto out opts itemIndent itemAtEof pairs
      YTagged tag inner | isBlockCollection inner -> do
        _ <- STArray.push "- " out
        dumpTaggedBlockInto out opts itemIndent itemAtEof tag inner
      YTagged tag (YString s) | opts.useLiteralBlocks && canDumpLiteralBlock opts s -> do
        _ <- STArray.push "- " out
        _ <- STArray.push (formatTagPrefix tag) out
        _ <- STArray.push " " out
        dumpLiteralBlockInto out opts depth itemAtEof s
      YString s | opts.useLiteralBlocks && canDumpLiteralBlock opts s -> do
        _ <- STArray.push "- " out
        dumpLiteralBlockInto out opts depth itemAtEof s
      _ -> do
        _ <- STArray.push "- " out
        dumpBlockInto out opts itemIndent itemAtEof item

dumpBlockMapInto :: forall r. STArray r String -> DumpOptions -> Int -> Boolean -> Array (Tuple YamlValue YamlValue) -> ST r Unit
dumpBlockMapInto out opts depth atEof pairs = do
  let pad = spaces (depth * opts.indent)
  let valDepth = depth + 1
  let len = Array.length pairs
  let lastIdx = len - 1
  ST.for 0 len \i -> do
    when (i > 0) (void (STArray.push "\n" out))
    let Tuple k v = unsafePartial (Array.unsafeIndex pairs i)
    let pairAtEof = atEof && i == lastIdx
    when (pad /= "") (void (STArray.push pad out))
    if isComplexKey k then do
      _ <- STArray.push "? " out
      dumpInlineInto out k
      _ <- STArray.push "\n" out
      when (pad /= "") (void (STArray.push pad out))
      _ <- STArray.push ":" out
      dumpMapValueInto out opts depth valDepth pairAtEof v
    else do
      dumpInlineKeyInto out k
      _ <- STArray.push ":" out
      dumpMapValueInto out opts depth valDepth pairAtEof v

dumpMapValueInto :: forall r. STArray r String -> DumpOptions -> Int -> Int -> Boolean -> YamlValue -> ST r Unit
dumpMapValueInto out opts depth valDepth valAtEof v
  | valDepth >= opts.inlineLevel = do
      _ <- STArray.push " " out
      dumpInlineInto out v
  | otherwise = case v of
      YSeq ys | not (Array.null ys) -> do
        _ <- STArray.push "\n" out
        dumpBlockSeqInto out opts valDepth valAtEof ys
      YMap ps | not (Array.null ps) -> do
        _ <- STArray.push "\n" out
        dumpBlockMapInto out opts valDepth valAtEof ps
      YTagged tag inner | isBlockCollection inner -> do
        _ <- STArray.push " " out
        dumpTaggedBlockInto out opts valDepth valAtEof tag inner
      YTagged tag (YString s) | opts.useLiteralBlocks && canDumpLiteralBlock opts s -> do
        _ <- STArray.push " " out
        _ <- STArray.push (formatTagPrefix tag) out
        _ <- STArray.push " " out
        dumpLiteralBlockInto out opts depth valAtEof s
      YString s | opts.useLiteralBlocks && canDumpLiteralBlock opts s -> do
        _ <- STArray.push " " out
        dumpLiteralBlockInto out opts depth valAtEof s
      _ -> do
        _ <- STArray.push " " out
        dumpBlockInto out opts valDepth valAtEof v

isBlockCollection :: YamlValue -> Boolean
isBlockCollection = case _ of
  YSeq xs -> not (Array.null xs)
  YMap ps -> not (Array.null ps)
  _ -> false

isComplexKey :: YamlValue -> Boolean
isComplexKey = case _ of
  YSeq _ -> true
  YMap _ -> true
  YTagged _ _ -> true
  YString s -> String.contains (String.Pattern "\n") s
  _ -> false

dumpInlineKeyInto :: forall r. STArray r String -> YamlValue -> ST r Unit
dumpInlineKeyInto out = case _ of
  YString s -> void (STArray.push (dumpKeyString s) out)
  other -> dumpInlineInto out other

-- | Dump a string in block scalar or plain/double-quoted form.
dumpBlockStringInto :: forall r. STArray r String -> DumpOptions -> Int -> Boolean -> String -> ST r Unit
dumpBlockStringInto out opts depth atEof s
  | opts.useLiteralBlocks && canDumpLiteralBlock opts s = dumpLiteralBlockInto out opts depth atEof s
  | isSafePlainString false s = void (STArray.push s out)
  | otherwise = void (STArray.push (escapeDoubleQuoted s) out)

dumpFlowString :: String -> String
dumpFlowString s
  | isSafePlainString true s = s
  | otherwise = escapeDoubleQuoted s

dumpKeyString :: String -> String
dumpKeyString s
  | s == "<<" = "\"<<\""
  | isSafePlainString true s = s
  | otherwise = escapeDoubleQuoted s

-- | Check if a multiline string can be safely and losslessly emitted as a literal '|' block scalar
-- | under the given DumpOptions (falls back to double-quoted when indent > 9 and an explicit
-- | indent indicator 1..9 would be required).
canDumpLiteralBlock :: DumpOptions -> String -> Boolean
canDumpLiteralBlock opts s =
  isEligibleLiteralBlock s
    && not (opts.indent > 9 && literalNeedsIndentHint s)

-- | Check if a multiline string can be safely and losslessly emitted as a literal '|' block scalar.
isEligibleLiteralBlock :: String -> Boolean
isEligibleLiteralBlock s =
  String.contains (String.Pattern "\n") s
    && countTrailingNewlines s <= 1
    && hasNonNewlineContent s
    && not (hasDisallowedLiteralChars s)

literalNeedsIndentHint :: String -> Boolean
literalNeedsIndentHint s =
  let
    trailNl = countTrailingNewlines s
    bodyStr =
      if trailNl == 0 then s
      else CU.slice 0 (CU.length s - 1) s
    lines = String.split (String.Pattern "\n") bodyStr
  in
    firstNonEmptyStartsWithSpace lines || allLinesEmpty lines

hasNonNewlineContent :: String -> Boolean
hasNonNewlineContent s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    go i
      | i >= len = Done false
      | otherwise =
          let c = charCodeAt cs i
          in if c /= 0x0A && c /= 0x20 then Done true else Loop (i + 1)
  in
    tailRec go 0

hasDisallowedLiteralChars :: String -> Boolean
hasDisallowedLiteralChars s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    go i
      | i >= len = Done false
      | otherwise =
          let c = charCodeAt cs i
          in
            -- Reject control chars (except \n and \t), CR, NEL, LS, PS, NBSP, DEL, C1, BOM
            if c == 0x0A || c == 0x09 then Loop (i + 1)
            else if c < 0x20 || (c >= 0x7F && c <= 0xA0) || c == 0x2028 || c == 0x2029 || c == 0xFEFF then Done true
            else Loop (i + 1)
  in
    tailRec go 0

-- | Emit a multiline string as a YAML 1.2 literal block scalar (`|`, `|-`, `|+`)
-- | with explicit indentation indicator when the first non-empty line starts with space/tab.
-- | Falls back to double-quoted if an indent indicator > 9 would be needed.
dumpLiteralBlockInto :: forall r. STArray r String -> DumpOptions -> Int -> Boolean -> String -> ST r Unit
dumpLiteralBlockInto out opts depth atEof s =
  let
    trailNl = countTrailingNewlines s
    chomp =
      if trailNl == 0 then "-"
      else if trailNl == 1 then ""
      else "+"
    bodyStr =
      if trailNl == 0 then s
      else CU.slice 0 (CU.length s - 1) s
    lines = String.split (String.Pattern "\n") bodyStr
    needsIndentHint = firstNonEmptyStartsWithSpace lines || allLinesEmpty lines
  in
    if needsIndentHint && opts.indent > 9 then
      void (STArray.push (escapeDoubleQuoted s) out)
    else do
      _ <- STArray.push "|" out
      when needsIndentHint (void (STArray.push (show opts.indent) out))
      when (chomp /= "") (void (STArray.push chomp out))
      _ <- STArray.push "\n" out
      let linePad = spaces ((depth + 1) * opts.indent)
      let len = Array.length lines
      ST.for 0 len \i -> do
        when (i > 0) (void (STArray.push "\n" out))
        let l = unsafePartial (Array.unsafeIndex lines i)
        when (l /= "") do
          when (linePad /= "") (void (STArray.push linePad out))
          void (STArray.push l out)
      -- YAML 1.2 section 8.1.1.2: clip/keep literal blocks at EOF require an actual
      -- trailing line break in the stream to preserve the final '\n'.
      when (atEof && trailNl > 0) (void (STArray.push "\n" out))

countTrailingNewlines :: String -> Int
countTrailingNewlines s =
  let
    cs = CU.toCharArray s
    go { i, acc }
      | i < 0 = Done acc
      | charCodeAt cs i == 0x0A = Loop { i: i - 1, acc: acc + 1 }
      | otherwise = Done acc
  in
    tailRec go { i: Array.length cs - 1, acc: 0 }

firstNonEmptyStartsWithSpace :: Array String -> Boolean
firstNonEmptyStartsWithSpace lines = tailRec go 0
  where
  len = Array.length lines
  go i
    | i >= len = Done false
    | otherwise =
        let l = unsafePartial (Array.unsafeIndex lines i)
        in
          if l == "" then Loop (i + 1)
          else case CU.charAt 0 l of
            Just c -> Done (c == ' ' || c == '\t')
            Nothing -> Done false

allLinesEmpty :: Array String -> Boolean
allLinesEmpty lines = tailRec go 0
  where
  len = Array.length lines
  go i
    | i >= len = Done true
    | otherwise =
        if unsafePartial (Array.unsafeIndex lines i) == "" then Loop (i + 1)
        else Done false

-- | Single-pass check whether a string can be safely emitted as an unquoted plain scalar
-- | in block (`isFlow = false`) or flow (`isFlow = true`) context.
isSafePlainString :: Boolean -> String -> Boolean
isSafePlainString isFlow s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    if len == 0 then false
    else
      let
        first = charCodeAt cs 0
        last = charCodeAt cs (len - 1)
      in
        if first == 0x20 || first == 0x09 || last == 0x20 || last == 0x09 then false
        else if isUnsafeFirstChar first then false
        else if startsWithDocMarker cs len then false
        else if isSpecialPlainString s then false
        else tailRec (scanPlain cs len isFlow) 0

scanPlain :: Array Char -> Int -> Boolean -> Int -> Step Int Boolean
scanPlain cs len isFlow i
  | i >= len = Done true
  | otherwise =
      let c = charCodeAt cs i
      in
        if c < 0x20 || (c >= 0x7F && c <= 0xA0) || c == 0x2028 || c == 0x2029 || c == 0xFEFF then
          Done false
        else if c == 0x3A then
          if i + 1 >= len then Done false
          else
            let next = charCodeAt cs (i + 1)
            in
              if next == 0x20 || next == 0x09 then Done false
              else if isFlow && (next == 0x2C || next == 0x5D || next == 0x7D) then Done false
              else Loop (i + 1)
        else if c == 0x23 && i > 0 then
          let prev = charCodeAt cs (i - 1)
          in if prev == 0x20 || prev == 0x09 then Done false else Loop (i + 1)
        else if isFlow && (c == 0x2C || c == 0x5B || c == 0x5D || c == 0x7B || c == 0x7D) then
          Done false
        else
          Loop (i + 1)

startsWithDocMarker :: Array Char -> Int -> Boolean
startsWithDocMarker cs len =
  len >= 3
    && ( (charCodeAt cs 0 == 0x2D && charCodeAt cs 1 == 0x2D && charCodeAt cs 2 == 0x2D)
         || (charCodeAt cs 0 == 0x2E && charCodeAt cs 1 == 0x2E && charCodeAt cs 2 == 0x2E)
       )
    && (len == 3 || charCodeAt cs 3 == 0x20 || charCodeAt cs 3 == 0x09)

isUnsafeFirstChar :: Int -> Boolean
isUnsafeFirstChar c =
  c == 0x2D    -- '-'
    || c == 0x3F -- '?'
    || c == 0x3A -- ':'
    || c == 0x2C -- ','
    || c == 0x5B -- '['
    || c == 0x5D -- ']'
    || c == 0x7B -- '{'
    || c == 0x7D -- '}'
    || c == 0x23 -- '#'
    || c == 0x26 -- '&'
    || c == 0x2A -- '*'
    || c == 0x21 -- '!'
    || c == 0x7C -- '|'
    || c == 0x3E -- '>'
    || c == 0x27 -- '\''
    || c == 0x22 -- '"'
    || c == 0x25 -- '%'
    || c == 0x40 -- '@'
    || c == 0x60 -- '`'

formatTagPrefix :: String -> String
formatTagPrefix tag =
  if CU.take 1 tag == "!" then tag
  else "!<" <> tag <> ">"

spaces :: Int -> String
spaces = case _ of
  0 -> ""
  1 -> " "
  2 -> "  "
  3 -> "   "
  4 -> "    "
  5 -> "     "
  6 -> "      "
  7 -> "       "
  8 -> "        "
  10 -> "          "
  12 -> "            "
  14 -> "              "
  16 -> "                "
  n
    | n < 0 -> ""
    | otherwise ->
        ST.run do
          arr <- STArray.new
          ST.for 0 n \_ -> void (STArray.push " " arr)
          parts <- STArray.unsafeFreeze arr
          pure (String.joinWith "" parts)

charCodeAt :: Array Char -> Int -> Int
charCodeAt cs i = toCharCode (unsafePartial (Array.unsafeIndex cs i))
