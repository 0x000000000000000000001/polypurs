module Toml.Parser
  ( parse
  , parseBytes
  , parseCodePoints
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Int as Int
import Data.Int.Bits ((.|.), shl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints as CP
import Partial.Unsafe (unsafePartial)
import Toml.Int64 as Int64
import Toml.Utf8 (asciiSliceToString, codePointsToString, decodeUtf8, stringToCodePoints)
import Toml.Value
  ( TomlDate(..)
  , TomlError(..)
  , TomlOffset(..)
  , TomlTable
  , TomlTime(..)
  , TomlValue(..)
  , daysInMonth
  , isValidOffset
  , maxNestingDepth
  )

-- | Table provenance for strict TOML v1.0.0 redefinition and dotted-key validation.
data TableKind
  = TkImplicit
  | TkDotted
  | TkExplicit

derive instance eqTableKind :: Eq TableKind

-- | Sparse metadata tree mirroring ONLY open tables and table-arrays (never scalars,
-- | static arrays, or closed inline tables). Allows building `TomlTable` directly with
-- | zero `NodeScalar` wrapping and zero post-parse `finalizeTable` tree rebuild.
data MetaNode
  = MetaTable TableKind (Map String MetaNode)
  | MetaTableArray (Array MetaNode)

data PathStep
  = StepKey String
  | StepLast String

type PRes a = Either TomlError { val :: a, pos :: Int }

unsafeIdx :: forall a. Array a -> Int -> a
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

fallbackCp :: CP.CodePoint
fallbackCp = CP.codePointFromChar '?'

-- | Parse a TOML v1.0.0 UTF-8 string into a TomlTable.
parse :: String -> Either TomlError TomlTable
parse input =
  case stringToCodePoints input of
    Left msg -> Left (TomlError { line: 1, col: 1, message: msg })
    Right cps -> parseCodePoints cps

-- | Parse raw UTF-8 bytes (each in 0..255) into a TomlTable, strictly validating UTF-8.
parseBytes :: Array Int -> Either TomlError TomlTable
parseBytes bytes =
  case decodeUtf8 bytes of
    Left msg -> Left (TomlError { line: 1, col: 1, message: msg })
    Right cps -> parseCodePoints cps

-- | Parse a validated array of Unicode scalar code points into a TomlTable.
parseCodePoints :: Array Int -> Either TomlError TomlTable
parseCodePoints cps =
  parseDocument cps (Array.length cps) 0 Map.empty (MetaTable TkExplicit Map.empty)

-- | Compute 1-based line and column lazily when building an error.
mkError :: Array Int -> Int -> String -> TomlError
mkError cps pos msg =
  let res = go 0 1 1
  in TomlError { line: res.line, col: res.col, message: msg }
  where
  len = Array.length cps
  limit = min pos len
  go i line col
    | i >= limit = { line, col }
    | otherwise =
        let c = unsafeIdx cps i
        in if c == 0x0A then go (i + 1) (line + 1) 1
           else go (i + 1) line (col + 1)

errAt :: forall a. Array Int -> Int -> String -> Either TomlError a
errAt cps pos msg = Left (mkError cps pos msg)

at :: Array Int -> Int -> Int -> Int
at cps len i = if i >= 0 && i < len then unsafeIdx cps i else -1

isWs :: Int -> Boolean
isWs c = c == 0x20 || c == 0x09

isDigit :: Int -> Boolean
isDigit c = c >= 0x30 && c <= 0x39

hexVal :: Int -> Int
hexVal c
  | c >= 0x30 && c <= 0x39 = c - 0x30
  | c >= 0x41 && c <= 0x46 = c - 0x37
  | c >= 0x61 && c <= 0x66 = c - 0x57
  | otherwise = -1

isBareKeyChar :: Int -> Boolean
isBareKeyChar c =
  (c >= 0x41 && c <= 0x5A)
    || (c >= 0x61 && c <= 0x7A)
    || (c >= 0x30 && c <= 0x39)
    || c == 0x5F
    || c == 0x2D

isCommentChar :: Int -> Boolean
isCommentChar c = c == 0x09 || (c >= 0x20 && c <= 0x7E) || c >= 0x80

isValueDelim :: Int -> Boolean
isValueDelim c =
  c == -1 || c == 0x20 || c == 0x09 || c == 0x0A || c == 0x0D
    || c == 0x23 || c == 0x2C || c == 0x5D || c == 0x7D

skipWs :: Array Int -> Int -> Int -> Int
skipWs cps len i
  | i >= len = i
  | otherwise =
      let c = unsafeIdx cps i
      in if c == 0x20 || c == 0x09 then skipWs cps len (i + 1)
         else i

-- | Unboxed comment skipper: returns `>= 0` end offset on success, `< 0` on error
-- | (zero `Either`/`Right` heap allocation on the hot path).
skipCommentRaw :: Array Int -> Int -> Int -> Int
skipCommentRaw cps len i
  | i >= len = i
  | otherwise =
      let c = unsafeIdx cps i
      in if c == 0x0A then i
         else if c == 0x0D then
           if at cps len (i + 1) == 0x0A then i
           else negate (i + 1)
         else if isCommentChar c then skipCommentRaw cps len (i + 1)
         else negate (i + 1)

-- | Slow error builder for `skipCommentRaw` failure (cold path only).
skipComment :: Array Int -> Int -> Int -> Either TomlError Int
skipComment cps len i
  | i >= len = Right i
  | otherwise =
      let c = unsafeIdx cps i
      in if c == 0x0A then Right i
         else if c == 0x0D then
           if at cps len (i + 1) == 0x0A then Right i
           else errAt cps i "Bare carriage return in comment"
         else if isCommentChar c then skipComment cps len (i + 1)
         else errAt cps i "Invalid control character in comment"

-- | Unboxed line-end verifier: returns `>= 0` next line start on success, `< 0` on error.
expectLineEndRaw :: Array Int -> Int -> Int -> Int
expectLineEndRaw cps len i0 =
  let i1 = skipWs cps len i0
  in if i1 >= len then i1
     else
       let c = unsafeIdx cps i1
       in if c == 0x23 then
            let i2 = skipCommentRaw cps len (i1 + 1)
            in if i2 < 0 then -1
               else if i2 >= len then i2
               else
                 let c2 = unsafeIdx cps i2
                 in if c2 == 0x0A then i2 + 1
                    else if c2 == 0x0D && at cps len (i2 + 1) == 0x0A then i2 + 2
                    else -1
          else if c == 0x0A then i1 + 1
          else if c == 0x0D then
            if at cps len (i1 + 1) == 0x0A then i1 + 2
            else -1
          else -1

-- | Skip optional whitespace, optional comment, and require newline or EOF.
expectLineEnd :: Array Int -> Int -> Int -> Either TomlError Int
expectLineEnd cps len i0 = do
  let i1 = skipWs cps len i0
  if i1 >= len then Right i1
  else
    let c = unsafeIdx cps i1
    in if c == 0x23 then do
         i2 <- skipComment cps len (i1 + 1)
         consumeOptionalNewline cps len i2
       else if c == 0x0A then Right (i1 + 1)
       else if c == 0x0D then
         if at cps len (i1 + 1) == 0x0A then Right (i1 + 2)
         else errAt cps i1 "Bare carriage return"
       else errAt cps i1 "Expected newline or end of input"

consumeOptionalNewline :: Array Int -> Int -> Int -> Either TomlError Int
consumeOptionalNewline cps len i
  | i >= len = Right i
  | otherwise =
      let c = unsafeIdx cps i
      in if c == 0x0A then Right (i + 1)
         else if c == 0x0D && at cps len (i + 1) == 0x0A then Right (i + 2)
         else errAt cps i "Expected newline or end of input"

-- | Unboxed whitespace/comment/newline skipper: returns `>= 0` next token offset on success,
-- | `< 0` on error (eliminates per-line `Right` allocations in `parseDocument` and `parseArray`).
skipWsCommentsNewlinesRaw :: Array Int -> Int -> Int -> Int
skipWsCommentsNewlinesRaw cps len i
  | i >= len = i
  | otherwise =
      let c = unsafeIdx cps i
      in if c == 0x20 || c == 0x09 || c == 0x0A then skipWsCommentsNewlinesRaw cps len (i + 1)
         else if c == 0x0D then
           if at cps len (i + 1) == 0x0A then skipWsCommentsNewlinesRaw cps len (i + 2)
           else -1
         else if c == 0x23 then
           let i' = skipCommentRaw cps len (i + 1)
           in if i' < 0 then -1
              else skipWsCommentsNewlinesRaw cps len i'
         else i

-- | Skip whitespace, comments, and newlines (cold error path reconstructs exact TomlError).
skipWsCommentsNewlines :: Array Int -> Int -> Int -> Either TomlError Int
skipWsCommentsNewlines cps len i0 =
  let res = skipWsCommentsNewlinesRaw cps len i0
  in if res >= 0 then Right res
     else skipWsCommentsNewlinesErr cps len i0

skipWsCommentsNewlinesErr :: Array Int -> Int -> Int -> Either TomlError Int
skipWsCommentsNewlinesErr cps len i0 = go i0
  where
  go i
    | i >= len = Right i
    | otherwise =
        let c = unsafeIdx cps i
        in if c == 0x20 || c == 0x09 || c == 0x0A then go (i + 1)
           else if c == 0x0D then
             if at cps len (i + 1) == 0x0A then go (i + 2)
             else errAt cps i "Bare carriage return"
           else if c == 0x23 then
             case skipComment cps len (i + 1) of
               Left e -> Left e
               Right i' -> go i'
           else Right i

-- | Write the active detached table (and its sparse metadata) back into `root` at `path`
-- | (once per header switch or EOF).
setTableAtPath :: TomlTable -> MetaNode -> Array PathStep -> TomlTable -> MetaNode -> { tbl :: TomlTable, meta :: MetaNode }
setTableAtPath rootTbl rootMeta path newTbl newMeta =
  let n = Array.length path
  in if n == 0 then { tbl: newTbl, meta: newMeta }
     else go 0 n rootTbl rootMeta
  where
  go idx n tbl meta
    | idx >= n = { tbl: newTbl, meta: newMeta }
    | otherwise =
        case unsafeIdx path idx, meta of
          StepKey k, MetaTable kind mm ->
            case Map.lookup k tbl, Map.lookup k mm of
              Just (TomlTable subT), Just subM ->
                let res = go (idx + 1) n subT subM
                in { tbl: Map.insert k (TomlTable res.tbl) tbl
                   , meta: MetaTable kind (Map.insert k res.meta mm)
                   }
              _, _ -> { tbl, meta }
          StepLast k, MetaTable kind mm ->
            case Map.lookup k tbl, Map.lookup k mm of
              Just (TomlArray elems), Just (MetaTableArray metaElems) ->
                let lastIdx = Array.length elems - 1
                in if lastIdx < 0 then { tbl, meta }
                   else
                     case unsafeIdx elems lastIdx of
                       TomlTable lastTbl ->
                         let res = go (idx + 1) n lastTbl (unsafeIdx metaElems lastIdx)
                             elems' = fromMaybe elems (Array.updateAt lastIdx (TomlTable res.tbl) elems)
                             metaElems' = fromMaybe metaElems (Array.updateAt lastIdx res.meta metaElems)
                         in { tbl: Map.insert k (TomlArray elems') tbl
                            , meta: MetaTable kind (Map.insert k (MetaTableArray metaElems') mm)
                            }
                       _ -> { tbl, meta }
              _, _ -> { tbl, meta }
          _, _ -> { tbl, meta }

-- | Top-level document loop using direct self-tail recursion (zero Step/state record allocs).
-- | Keeps the active table detached in `curTbl`/`curMeta` between headers to avoid
-- | repeated root-to-leaf traversals on every key-value statement.
parseDocument :: Array Int -> Int -> Int -> TomlTable -> MetaNode -> Either TomlError TomlTable
parseDocument cps len i0 rootTbl0 rootMeta0 =
  go i0 rootTbl0 rootMeta0 [] rootTbl0 rootMeta0
  where
  go pos rootTbl rootMeta path curTbl curMeta =
    let i = skipWsCommentsNewlinesRaw cps len pos
    in if i < 0 then
         case skipWsCommentsNewlinesErr cps len pos of
           Left e -> Left e
           Right _ -> errAt cps pos "Invalid syntax"
       else if i >= len then
         if Array.null path then Right curTbl
         else Right (setTableAtPath rootTbl rootMeta path curTbl curMeta).tbl
       else
         let c = unsafeIdx cps i
         in if c == 0x5B then
              let committed =
                    if Array.null path then { tbl: curTbl, meta: curMeta }
                    else setTableAtPath rootTbl rootMeta path curTbl curMeta
              in if at cps len (i + 1) == 0x5B then
                   case parseArrayHeader i committed.tbl committed.meta of
                     Left e -> Left e
                     Right next -> go next.pos next.rootTbl next.rootMeta next.path next.curTbl next.curMeta
                 else
                   case parseStdHeader i committed.tbl committed.meta of
                     Left e -> Left e
                     Right next -> go next.pos next.rootTbl next.rootMeta next.path next.curTbl next.curMeta
            else if isBareKeyChar c then
              let
                end = scanBareKey cps len (i + 1)
                p1 = skipWs cps len end
                c1 = at cps len p1
              in if c1 == 0x3D then
                   let
                     pathLen = Array.length path
                   in if maxNestingDepth - pathLen <= 0 then
                        errAt cps i "Maximum nesting depth exceeded in key path"
                      else
                        let
                          key = asciiSliceToString cps i end
                          p2 = skipWs cps len (p1 + 1)
                        in case parseValue cps len p2 pathLen of
                             Left e -> Left e
                             Right vr ->
                               let p3raw = expectLineEndRaw cps len vr.pos
                               in if p3raw >= 0 then
                                    case Map.lookup key curTbl of
                                      Just _ -> errAt cps i ("Duplicate key '" <> key <> "'")
                                      Nothing -> go p3raw rootTbl rootMeta path (Map.insert key vr.val curTbl) curMeta
                                  else
                                    case expectLineEnd cps len vr.pos of
                                      Left e -> Left e
                                      Right p3 ->
                                        case Map.lookup key curTbl of
                                          Just _ -> errAt cps i ("Duplicate key '" <> key <> "'")
                                          Nothing -> go p3 rootTbl rootMeta path (Map.insert key vr.val curTbl) curMeta
                 else
                   case parseKvStatement i path curTbl curMeta of
                     Left e -> Left e
                     Right next -> go next.pos rootTbl rootMeta path next.curTbl next.curMeta
            else
              case parseKvStatement i path curTbl curMeta of
                Left e -> Left e
                Right next -> go next.pos rootTbl rootMeta path next.curTbl next.curMeta

  parseArrayHeader i rootTbl rootMeta = do
    kr <- parseKey cps len (i + 2) maxNestingDepth
    let p1 = skipWs cps len kr.pos
    if at cps len p1 == 0x5D && at cps len (p1 + 1) == 0x5D then do
      let p2raw = expectLineEndRaw cps len (p1 + 2)
      p2 <- if p2raw >= 0 then Right p2raw else expectLineEnd cps len (p1 + 2)
      res <- openArrayTable cps i rootTbl rootMeta kr.val
      Right { pos: p2, rootTbl: res.rootTbl, rootMeta: res.rootMeta, path: res.path, curTbl: res.curTbl, curMeta: res.curMeta }
    else errAt cps p1 "Expected ']]' to close array-of-tables header"

  parseStdHeader i rootTbl rootMeta = do
    kr <- parseKey cps len (i + 1) maxNestingDepth
    let p1 = skipWs cps len kr.pos
    if at cps len p1 == 0x5D then do
      let p2raw = expectLineEndRaw cps len (p1 + 1)
      p2 <- if p2raw >= 0 then Right p2raw else expectLineEnd cps len (p1 + 1)
      res <- openStdTable cps i rootTbl rootMeta kr.val
      Right { pos: p2, rootTbl: res.rootTbl, rootMeta: res.rootMeta, path: res.path, curTbl: res.curTbl, curMeta: res.curMeta }
    else errAt cps p1 "Expected ']' to close table header"

  parseKvStatement i currentPath curTbl curMeta = do
    let pathLen = Array.length currentPath
    let remaining = maxNestingDepth - pathLen
    if remaining <= 0 then errAt cps i "Maximum nesting depth exceeded in key path"
    else do
      first <- parseSimpleKey cps len i
      let p1 = skipWs cps len first.pos
      let c1 = at cps len p1
      if c1 == 0x3D then do
        -- Fast single-key path: inserts straight into `curTbl` without touching `curMeta`.
        let p2 = skipWs cps len (p1 + 1)
        vr <- parseValue cps len p2 pathLen
        let p3raw = expectLineEndRaw cps len vr.pos
        if p3raw >= 0 then do
          curTbl' <- insertSingleKey cps i curTbl first.val vr.val
          Right { pos: p3raw, curTbl: curTbl', curMeta }
        else do
          p3 <- expectLineEnd cps len vr.pos
          curTbl' <- insertSingleKey cps i curTbl first.val vr.val
          Right { pos: p3, curTbl: curTbl', curMeta }
      else if c1 == 0x2E then do
        -- Dotted key path
        kr <- parseKeyTail cps len first.val p1 remaining
        let pEq = skipWs cps len kr.pos
        if at cps len pEq /= 0x3D then errAt cps pEq "Expected '=' after key"
        else do
          let p2 = skipWs cps len (pEq + 1)
          let valDepth = pathLen + Array.length kr.val - 1
          vr <- parseValue cps len p2 valDepth
          let p3raw = expectLineEndRaw cps len vr.pos
          if p3raw >= 0 then do
            res <- insertIntoCurrentTable cps i curTbl curMeta kr.val vr.val
            Right { pos: p3raw, curTbl: res.tbl, curMeta: res.meta }
          else do
            p3 <- expectLineEnd cps len vr.pos
            res <- insertIntoCurrentTable cps i curTbl curMeta kr.val vr.val
            Right { pos: p3, curTbl: res.tbl, curMeta: res.meta }
      else
        errAt cps p1 "Expected '=' after key"

-- | Parse a dotted key: simple-key (ws '.' ws simple-key)*
parseKey :: Array Int -> Int -> Int -> Int -> PRes (Array String)
parseKey cps len i0 maxSegments
  | maxSegments <= 0 = errAt cps i0 "Maximum nesting depth exceeded in key path"
  | otherwise = do
      let p0 = skipWs cps len i0
      first <- parseSimpleKey cps len p0
      let p1 = skipWs cps len first.pos
      if at cps len p1 /= 0x2E then
        Right { val: [ first.val ], pos: first.pos }
      else
        parseKeyTail cps len first.val p1 maxSegments

-- | Parse the `. key (. key)*` tail after the first simple key using direct self-tail recursion.
parseKeyTail :: Array Int -> Int -> String -> Int -> Int -> PRes (Array String)
parseKeyTail cps len firstVal pDot0 maxSegments =
  go pDot0 [ firstVal ] 1
  where
  go pos acc count =
    let p1 = skipWs cps len pos
    in if at cps len p1 == 0x2E then
         if count >= maxSegments then
           errAt cps p1 "Maximum nesting depth exceeded in key path"
         else
           let p2 = skipWs cps len (p1 + 1)
           in case parseSimpleKey cps len p2 of
                Left e -> Left e
                Right next ->
                  go next.pos (Array.snoc acc next.val) (count + 1)
       else
         Right { val: acc, pos }

parseSimpleKey :: Array Int -> Int -> Int -> PRes String
parseSimpleKey cps len i =
  let c = at cps len i
  in if c == 0x22 then
       if at cps len (i + 1) == 0x22 && at cps len (i + 2) == 0x22 then
         errAt cps i "Multiline basic string cannot be used as a key"
       else
         parseBasicString cps len (i + 1)
     else if c == 0x27 then
       if at cps len (i + 1) == 0x27 && at cps len (i + 2) == 0x27 then
         errAt cps i "Multiline literal string cannot be used as a key"
       else
         parseLiteralString cps len (i + 1)
     else if isBareKeyChar c then
       let end = scanBareKey cps len (i + 1)
       in Right { val: asciiSliceToString cps i end, pos: end }
     else
       errAt cps i "Expected key"

scanBareKey :: Array Int -> Int -> Int -> Int
scanBareKey cps len i
  | i >= len = i
  | isBareKeyChar (unsafeIdx cps i) = scanBareKey cps len (i + 1)
  | otherwise = i

-- | Parse a single-line basic string starting right after the opening '"'.
-- | Fast single-pass scan; falls back to STArray CodePoint on '\'.
parseBasicString :: Array Int -> Int -> Int -> PRes String
parseBasicString cps len start = scanPlain start
  where
  scanPlain i
    | i >= len = errAt cps i "Unterminated basic string"
    | otherwise =
        let c = unsafeIdx cps i
        in if c == 0x22 then
             Right { val: asciiSliceToString cps start i, pos: i + 1 }
           else if c == 0x5C then
             parseBasicStringEscaped cps len start i
           else if c == 0x09 || (c >= 0x20 && c <= 0x7E) || c >= 0x80 then
             scanPlain (i + 1)
           else
             errAt cps i "Invalid control character in basic string"

parseBasicStringEscaped :: Array Int -> Int -> Int -> Int -> PRes String
parseBasicStringEscaped cps len start firstEsc = ST.run do
  let fb = fallbackCp
  out <- STArray.new
  ST.for start firstEsc \k ->
    STArray.push (fromMaybe fb (toEnum (unsafeIdx cps k))) out
  posRef <- STRef.new (firstEsc + 0)
  errRef <- STRef.new (Nothing :: Maybe TomlError)
  doneRef <- STRef.new 0
  ST.while
    ( do
        d <- STRef.read doneRef
        pure (d == 0)
    ) do
    i <- STRef.read posRef
    let c = at cps len i
    if c == -1 then do
      _ <- STRef.write (Just (mkError cps i "Unterminated basic string")) errRef
      STRef.write 1 doneRef
    else if c == 0x22 then do
      _ <- STRef.write (i + 1) posRef
      STRef.write 1 doneRef
    else if c == 0x5C then
      case parseEscape cps len i of
        Left err -> do
          _ <- STRef.write (Just err) errRef
          STRef.write 1 doneRef
        Right r -> do
          _ <- STArray.push (fromMaybe fb (toEnum r.val)) out
          STRef.write (r.pos + 0) posRef
    else if c == 0x09 || (c >= 0x20 && c <= 0x7E) || c >= 0x80 then do
      _ <- STArray.push (fromMaybe fb (toEnum c)) out
      STRef.write (i + 1) posRef
    else do
      _ <- STRef.write (Just (mkError cps i "Invalid control character in basic string")) errRef
      STRef.write 1 doneRef
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> do
      arr <- STArray.unsafeFreeze out
      endP <- STRef.read posRef
      pure (Right { val: CP.fromCodePointArray arr, pos: endP })

-- | Parse a TOML v1.0.0 escape sequence starting at '\'.
parseEscape :: Array Int -> Int -> Int -> PRes Int
parseEscape cps len i =
  let c = at cps len (i + 1)
  in case c of
       0x62 -> Right { val: 0x08, pos: i + 2 } -- \b
       0x74 -> Right { val: 0x09, pos: i + 2 } -- \t
       0x6E -> Right { val: 0x0A, pos: i + 2 } -- \n
       0x66 -> Right { val: 0x0C, pos: i + 2 } -- \f
       0x72 -> Right { val: 0x0D, pos: i + 2 } -- \r
       0x22 -> Right { val: 0x22, pos: i + 2 } -- \"
       0x5C -> Right { val: 0x5C, pos: i + 2 } -- \\
       0x75 -> parseUnicodeEscape cps len (i + 2) 4
       0x55 -> parseUnicodeEscape cps len (i + 2) 8
       _ -> errAt cps i "Invalid escape sequence in basic string"

parseUnicodeEscape :: Array Int -> Int -> Int -> Int -> PRes Int
parseUnicodeEscape cps len start count = go 0 0
  where
  go k acc
    | k >= count =
        if acc < 0 || acc > 0x10FFFF || (acc >= 0xD800 && acc <= 0xDFFF) then
          errAt cps start "Unicode escape is not a valid scalar value"
        else
          Right { val: acc, pos: start + count }
    | otherwise =
        let hv = hexVal (at cps len (start + k))
        in if hv < 0 then errAt cps (start + k) "Invalid hex digit in Unicode escape"
           else
             let next = (acc `shl` 4) .|. hv
             in if next < 0 || next > 0x10FFFF then
                  errAt cps start "Unicode escape out of range (> U+10FFFF)"
                else
                  go (k + 1) next

-- | Count consecutive occurrences of code point `target` starting at `i`.
countRun :: Array Int -> Int -> Int -> Int -> Int
countRun cps len i target = go i 0
  where
  go p acc
    | p >= len = acc
    | unsafeIdx cps p == target = go (p + 1) (acc + 1)
    | otherwise = acc

-- | Parse a multiline basic string starting right after the opening '"""'.
parseMultilineBasicString :: Array Int -> Int -> Int -> PRes String
parseMultilineBasicString cps len start0 =
  let start =
        if at cps len start0 == 0x0A then start0 + 1
        else if at cps len start0 == 0x0D && at cps len (start0 + 1) == 0x0A then start0 + 2
        else start0
  in ST.run do
    out <- STArray.new
    posRef <- STRef.new start
    errRef <- STRef.new (Nothing :: Maybe TomlError)
    doneRef <- STRef.new false
    let
      skipTrimmedWs p =
        let c = at cps len p
        in if isWs c || c == 0x0A then skipTrimmedWs (p + 1)
           else if c == 0x0D then
             if at cps len (p + 1) == 0x0A then skipTrimmedWs (p + 2)
             else Left (mkError cps p "Bare carriage return in line-ending backslash")
           else Right p

    ST.while (not <$> STRef.read doneRef) do
      i <- STRef.read posRef
      let c = at cps len i
      if c == -1 then do
        void $ STRef.write (Just (mkError cps i "Unterminated multiline basic string")) errRef
        void $ STRef.write true doneRef
      else if c == 0x22 then do
        let n = countRun cps len i 0x22
        if n == 1 then do
          void $ STArray.push 0x22 out
          void $ STRef.write (i + 1) posRef
        else if n == 2 then do
          void $ STArray.push 0x22 out
          void $ STArray.push 0x22 out
          void $ STRef.write (i + 2) posRef
        else if n == 3 then do
          void $ STRef.write (i + 3) posRef
          void $ STRef.write true doneRef
        else if n == 4 then do
          void $ STArray.push 0x22 out
          void $ STRef.write (i + 4) posRef
          void $ STRef.write true doneRef
        else if n == 5 then do
          void $ STArray.push 0x22 out
          void $ STArray.push 0x22 out
          void $ STRef.write (i + 5) posRef
          void $ STRef.write true doneRef
        else do
          void $ STRef.write (Just (mkError cps i "Too many consecutive double quotes in multiline basic string")) errRef
          void $ STRef.write true doneRef
      else if c == 0x5C then do
        let next = at cps len (i + 1)
        if isWs next || next == 0x0A || next == 0x0D then do
          let afterWs = skipWs cps len (i + 1)
          let nc = at cps len afterWs
          if nc == 0x0A then
            case skipTrimmedWs (afterWs + 1) of
              Left e -> do
                void $ STRef.write (Just e) errRef
                void $ STRef.write true doneRef
              Right p' ->
                void $ STRef.write p' posRef
          else if nc == 0x0D && at cps len (afterWs + 1) == 0x0A then
            case skipTrimmedWs (afterWs + 2) of
              Left e -> do
                void $ STRef.write (Just e) errRef
                void $ STRef.write true doneRef
              Right p' ->
                void $ STRef.write p' posRef
          else do
            void $ STRef.write (Just (mkError cps afterWs "Expected newline after line-ending backslash")) errRef
            void $ STRef.write true doneRef
        else
          case parseEscape cps len i of
            Left e -> do
              void $ STRef.write (Just e) errRef
              void $ STRef.write true doneRef
            Right r -> do
              void $ STArray.push r.val out
              void $ STRef.write r.pos posRef
      else if c == 0x0A then do
        void $ STArray.push 0x0A out
        void $ STRef.write (i + 1) posRef
      else if c == 0x0D then
        if at cps len (i + 1) == 0x0A then do
          void $ STArray.push 0x0D out
          void $ STArray.push 0x0A out
          void $ STRef.write (i + 2) posRef
        else do
          void $ STRef.write (Just (mkError cps i "Bare carriage return in multiline basic string")) errRef
          void $ STRef.write true doneRef
      else if c == 0x09 || (c >= 0x20 && c <= 0x7E) || c >= 0x80 then do
        void $ STArray.push c out
        void $ STRef.write (i + 1) posRef
      else do
        void $ STRef.write (Just (mkError cps i "Invalid control character in multiline basic string")) errRef
        void $ STRef.write true doneRef

    mErr <- STRef.read errRef
    case mErr of
      Just e -> pure (Left e)
      Nothing -> do
        arr <- STArray.unsafeFreeze out
        endP <- STRef.read posRef
        pure (Right { val: codePointsToString arr, pos: endP })

-- | Parse a single-line literal string starting right after the opening '\''.
parseLiteralString :: Array Int -> Int -> Int -> PRes String
parseLiteralString cps len start = go start
  where
  go i
    | i >= len = errAt cps i "Unterminated literal string"
    | otherwise =
        let c = unsafeIdx cps i
        in if c == 0x27 then
             Right { val: asciiSliceToString cps start i, pos: i + 1 }
           else if c == 0x09 || (c >= 0x20 && c <= 0x7E) || c >= 0x80 then
             go (i + 1)
           else
             errAt cps i "Invalid control character in literal string"

-- | Parse a multiline literal string starting right after the opening "'''".
parseMultilineLiteralString :: Array Int -> Int -> Int -> PRes String
parseMultilineLiteralString cps len start0 =
  let start =
        if at cps len start0 == 0x0A then start0 + 1
        else if at cps len start0 == 0x0D && at cps len (start0 + 1) == 0x0A then start0 + 2
        else start0
  in ST.run do
    out <- STArray.new
    posRef <- STRef.new start
    errRef <- STRef.new (Nothing :: Maybe TomlError)
    doneRef <- STRef.new false

    ST.while (not <$> STRef.read doneRef) do
      i <- STRef.read posRef
      let c = at cps len i
      if c == -1 then do
        void $ STRef.write (Just (mkError cps i "Unterminated multiline literal string")) errRef
        void $ STRef.write true doneRef
      else if c == 0x27 then do
        let n = countRun cps len i 0x27
        if n == 1 then do
          void $ STArray.push 0x27 out
          void $ STRef.write (i + 1) posRef
        else if n == 2 then do
          void $ STArray.push 0x27 out
          void $ STArray.push 0x27 out
          void $ STRef.write (i + 2) posRef
        else if n == 3 then do
          void $ STRef.write (i + 3) posRef
          void $ STRef.write true doneRef
        else if n == 4 then do
          void $ STArray.push 0x27 out
          void $ STRef.write (i + 4) posRef
          void $ STRef.write true doneRef
        else if n == 5 then do
          void $ STArray.push 0x27 out
          void $ STArray.push 0x27 out
          void $ STRef.write (i + 5) posRef
          void $ STRef.write true doneRef
        else do
          void $ STRef.write (Just (mkError cps i "Too many consecutive single quotes in multiline literal string")) errRef
          void $ STRef.write true doneRef
      else if c == 0x0A then do
        void $ STArray.push 0x0A out
        void $ STRef.write (i + 1) posRef
      else if c == 0x0D then
        if at cps len (i + 1) == 0x0A then do
          void $ STArray.push 0x0D out
          void $ STArray.push 0x0A out
          void $ STRef.write (i + 2) posRef
        else do
          void $ STRef.write (Just (mkError cps i "Bare carriage return in multiline literal string")) errRef
          void $ STRef.write true doneRef
      else if c == 0x09 || (c >= 0x20 && c <= 0x7E) || c >= 0x80 then do
        void $ STArray.push c out
        void $ STRef.write (i + 1) posRef
      else do
        void $ STRef.write (Just (mkError cps i "Invalid control character in multiline literal string")) errRef
        void $ STRef.write true doneRef

    mErr <- STRef.read errRef
    case mErr of
      Just e -> pure (Left e)
      Nothing -> do
        arr <- STArray.unsafeFreeze out
        endP <- STRef.read posRef
        pure (Right { val: codePointsToString arr, pos: endP })

-- | Parse any TOML value directly into `TomlValue` (zero `NodeScalar` wrapping).
parseValue :: Array Int -> Int -> Int -> Int -> PRes TomlValue
parseValue cps len i depth =
  let c = at cps len i
  in if c == -1 then errAt cps i "Expected value, found end of input"
     else if c == 0x22 then do
       r <-
         if at cps len (i + 1) == 0x22 && at cps len (i + 2) == 0x22 then
           parseMultilineBasicString cps len (i + 3)
         else
           parseBasicString cps len (i + 1)
       Right { val: TomlString r.val, pos: r.pos }
     else if c == 0x27 then do
       r <-
         if at cps len (i + 1) == 0x27 && at cps len (i + 2) == 0x27 then
           parseMultilineLiteralString cps len (i + 3)
         else
           parseLiteralString cps len (i + 1)
       Right { val: TomlString r.val, pos: r.pos }
     else if c == 0x5B then
       parseArray cps len (i + 1) (depth + 1)
     else if c == 0x7B then
       parseInlineTable cps len (i + 1) (depth + 1)
     else if c == 0x74 then
       if at cps len (i + 1) == 0x72 && at cps len (i + 2) == 0x75 && at cps len (i + 3) == 0x65
         && isValueDelim (at cps len (i + 4))
       then
         Right { val: TomlBool true, pos: i + 4 }
       else errAt cps i "Invalid value starting with 't'"
     else if c == 0x66 then
       if at cps len (i + 1) == 0x61 && at cps len (i + 2) == 0x6C && at cps len (i + 3) == 0x73 && at cps len (i + 4) == 0x65
         && isValueDelim (at cps len (i + 5))
       then
         Right { val: TomlBool false, pos: i + 5 }
       else errAt cps i "Invalid value starting with 'f'"
     else if c == 0x69 then
       if at cps len (i + 1) == 0x6E && at cps len (i + 2) == 0x66
         && isValueDelim (at cps len (i + 3))
       then
         Right { val: TomlFloat Number.infinity, pos: i + 3 }
       else errAt cps i "Invalid value starting with 'i'"
     else if c == 0x6E then
       if at cps len (i + 1) == 0x61 && at cps len (i + 2) == 0x6E
         && isValueDelim (at cps len (i + 3))
       then
         Right { val: TomlFloat Number.nan, pos: i + 3 }
       else errAt cps i "Invalid value starting with 'n'"
     else if c == 0x2B || c == 0x2D || isDigit c then
       parseNumberOrDateTime cps len i
     else
       errAt cps i "Unexpected character while parsing value"

-- | Parse an array '[ ... ]' directly into `TomlArray elems`.
parseArray :: Array Int -> Int -> Int -> Int -> PRes TomlValue
parseArray cps len i0 depth
  | depth > maxNestingDepth = errAt cps i0 "Maximum nesting depth exceeded in array"
  | otherwise = do
      let p0raw = skipWsCommentsNewlinesRaw cps len i0
      p0 <- if p0raw >= 0 then Right p0raw else skipWsCommentsNewlinesErr cps len i0
      if at cps len p0 == 0x5D then
        Right { val: TomlArray [], pos: p0 + 1 }
      else ST.run do
        out <- STArray.new
        posRef <- STRef.new (p0 + 0)
        errRef <- STRef.new (Nothing :: Maybe TomlError)
        doneRef <- STRef.new 0
        ST.while
          ( do
              d <- STRef.read doneRef
              pure (d == 0)
          ) do
          p <- STRef.read posRef
          case parseValue cps len p depth of
            Left e -> do
              _ <- STRef.write (Just e) errRef
              STRef.write 1 doneRef
            Right vr -> do
              _ <- STArray.push vr.val out
              let p1 = skipWsCommentsNewlinesRaw cps len vr.pos
              if p1 < 0 then
                case skipWsCommentsNewlinesErr cps len vr.pos of
                  Left e -> do
                    _ <- STRef.write (Just e) errRef
                    STRef.write 1 doneRef
                  Right _ -> STRef.write 1 doneRef
              else do
                let c = at cps len p1
                if c == 0x5D then do
                  _ <- STRef.write (p1 + 1) posRef
                  STRef.write 1 doneRef
                else if c == 0x2C then do
                  let p2 = skipWsCommentsNewlinesRaw cps len (p1 + 1)
                  if p2 < 0 then
                    case skipWsCommentsNewlinesErr cps len (p1 + 1) of
                      Left e -> do
                        _ <- STRef.write (Just e) errRef
                        STRef.write 1 doneRef
                      Right _ -> STRef.write 1 doneRef
                  else if at cps len p2 == 0x5D then do
                    _ <- STRef.write (p2 + 1) posRef
                    STRef.write 1 doneRef
                  else
                    STRef.write (p2 + 0) posRef
                else do
                  _ <- STRef.write (Just (mkError cps p1 "Expected ',' or ']' in array")) errRef
                  STRef.write 1 doneRef
        mErr <- STRef.read errRef
        case mErr of
          Just e -> pure (Left e)
          Nothing -> do
            elems <- STArray.unsafeFreeze out
            endPos <- STRef.read posRef
            pure (Right { val: TomlArray elems, pos: endPos })

-- | Parse an inline table '{ ... }' (TOML v1.0.0: single line, no trailing comma)
-- | directly into `TomlTable`, discarding the temporary `MetaNode` at closing `}`.
parseInlineTable :: Array Int -> Int -> Int -> Int -> PRes TomlValue
parseInlineTable cps len i0 depth
  | depth > maxNestingDepth = errAt cps i0 "Maximum nesting depth exceeded in inline table"
  | otherwise =
      let p0 = skipWs cps len i0
      in if at cps len p0 == 0x7D then
           Right { val: TomlTable Map.empty, pos: p0 + 1 }
         else
           go p0 Map.empty (MetaTable TkExplicit Map.empty)
  where
  go pos tbl meta =
    let p0 = skipWs cps len pos
    in case parseEntry p0 tbl meta of
         Left e -> Left e
         Right res ->
           let p3 = skipWs cps len res.pos
               c = at cps len p3
           in if c == 0x7D then
                Right { val: TomlTable res.tbl, pos: p3 + 1 }
              else if c == 0x2C then
                let p4 = skipWs cps len (p3 + 1)
                in if at cps len p4 == 0x7D then
                     errAt cps p4 "Trailing comma is not allowed in TOML v1.0.0 inline table"
                   else
                     go p4 res.tbl res.meta
              else
                errAt cps p3 "Expected ',' or '}' in inline table"

  parseEntry p0 tbl meta = do
    let remaining = maxNestingDepth - depth + 1
    if remaining <= 0 then errAt cps p0 "Maximum nesting depth exceeded in key path"
    else do
      first <- parseSimpleKey cps len p0
      let p1 = skipWs cps len first.pos
      let c1 = at cps len p1
      if c1 == 0x3D then do
        let p2 = skipWs cps len (p1 + 1)
        vr <- parseValue cps len p2 depth
        tbl' <- insertSingleKey cps p0 tbl first.val vr.val
        Right { tbl: tbl', meta, pos: vr.pos }
      else if c1 == 0x2E then do
        kr <- parseKeyTail cps len first.val p1 remaining
        let pEq = skipWs cps len kr.pos
        if at cps len pEq /= 0x3D then errAt cps pEq "Expected '=' in inline table"
        else do
          let p2 = skipWs cps len (pEq + 1)
          let valDepth = depth + Array.length kr.val - 1
          vr <- parseValue cps len p2 valDepth
          res <- insertIntoCurrentTable cps p0 tbl meta kr.val vr.val
          Right { tbl: res.tbl, meta: res.meta, pos: vr.pos }
      else
        errAt cps p1 "Expected '=' in inline table"

-- | Dispatch numbers (decimal/hex/oct/bin int, float, signed inf/nan) and RFC 3339 date/time values.
parseNumberOrDateTime :: Array Int -> Int -> Int -> PRes TomlValue
parseNumberOrDateTime cps len i =
  let c0 = unsafeIdx cps i
  in if isDigit c0 && isDigit (at cps len (i + 1)) && at cps len (i + 2) == 0x3A then
       parseLocalTimeNode cps len i
     else if isDigit c0 && isDigit (at cps len (i + 1)) && isDigit (at cps len (i + 2)) && isDigit (at cps len (i + 3)) && at cps len (i + 4) == 0x2D then
       parseDateOrDateTimeNode cps len i
     else if (c0 == 0x2B || c0 == 0x2D)
       && at cps len (i + 1) == 0x69 && at cps len (i + 2) == 0x6E && at cps len (i + 3) == 0x66
       && isValueDelim (at cps len (i + 4))
     then
       let v = if c0 == 0x2D then negate Number.infinity else Number.infinity
       in Right { val: TomlFloat v, pos: i + 4 }
     else if (c0 == 0x2B || c0 == 0x2D)
       && at cps len (i + 1) == 0x6E && at cps len (i + 2) == 0x61 && at cps len (i + 3) == 0x6E
       && isValueDelim (at cps len (i + 4))
     then
       Right { val: TomlFloat Number.nan, pos: i + 4 }
     else if c0 == 0x30 && at cps len (i + 1) == 0x78 then
       parseRadixInt cps len i (i + 2) 16
     else if c0 == 0x30 && at cps len (i + 1) == 0x6F then
       parseRadixInt cps len i (i + 2) 8
     else if c0 == 0x30 && at cps len (i + 1) == 0x62 then
       parseRadixInt cps len i (i + 2) 2
     else
       parseDecimalIntOrFloat cps len i

-- | Fast pure accumulation of small radix integers without underscores.
-- | Returns -1 if any underscore or invalid char is encountered.
scanFastRadix :: Array Int -> Int -> Int -> Int -> Int -> Int
scanFastRadix cps i end base acc
  | i >= end = acc
  | otherwise =
      let d = hexVal (unsafeIdx cps i)
      in if d >= 0 && d < base then
           scanFastRadix cps (i + 1) end base (acc * base + d)
         else -1

-- | Parse hex (16), octal (8), or binary (2) integer literal after 0x/0o/0b prefix.
parseRadixInt :: Array Int -> Int -> Int -> Int -> Int -> PRes TomlValue
parseRadixInt cps len origStart start base =
  let end = scanTokenEnd cps len start
      n = end - start
  in if n <= 0 then errAt cps origStart "Incomplete prefixed integer literal"
     else
       let maxFast = if base == 16 then 7 else if base == 8 then 9 else 30
           fastVal = if n <= maxFast then scanFastRadix cps start end base 0 else -1
       in if fastVal >= 0 then
            Right { val: TomlInt (Int64.fromInt fastVal), pos: end }
          else do
            digits <- extractRadixDigits cps len start end base
            case Int64.parseWithBase false base digits of
              Nothing -> errAt cps origStart "Integer literal out of signed 64-bit range"
              Just v -> Right { val: TomlInt v, pos: end }

scanTokenEnd :: Array Int -> Int -> Int -> Int
scanTokenEnd cps len i
  | i >= len = i
  | isValueDelim (unsafeIdx cps i) = i
  | otherwise = scanTokenEnd cps len (i + 1)

extractRadixDigits :: Array Int -> Int -> Int -> Int -> Int -> Either TomlError (Array Int)
extractRadixDigits cps len start end base = go start false []
  where
  go i prevUs acc
    | i >= end =
        if prevUs || Array.length acc == 0 then
          errAt cps start "Invalid underscore placement in integer literal"
        else
          Right acc
    | otherwise =
        let c = at cps len i
        in if c == 0x5F then
             if i == start || prevUs then
               errAt cps i "Invalid underscore in integer literal"
             else
               go (i + 1) true acc
           else
             let d = hexVal c
             in if d >= 0 && d < base then
                  go (i + 1) false (Array.snoc acc d)
                else
                  errAt cps i "Invalid digit in prefixed integer literal"

-- | Fast pure accumulation of small unsigned decimal integers (<= 9 digits, no underscores).
-- | Returns -1 if any non-digit is encountered.
scanFastDecInt :: Array Int -> Int -> Int -> Int -> Int
scanFastDecInt cps i end acc
  | i >= end = acc
  | otherwise =
      let c = unsafeIdx cps i
      in if c >= 0x30 && c <= 0x39 then
           scanFastDecInt cps (i + 1) end (acc * 10 + (c - 48))
         else -1

-- | Validate a simple underscore-free TOML float token `[p0, end)` (after optional +/- sign).
-- | Returns true iff it is a valid TOML float without underscores.
isSimpleFloatNoUs :: Array Int -> Int -> Int -> Boolean
isSimpleFloatNoUs cps p0 end =
  let c0 = unsafeIdx cps p0
      intEnd =
        if c0 == 0x30 then p0 + 1
        else if c0 >= 0x31 && c0 <= 0x39 then scanDigitsBounded cps (p0 + 1) end
        else -1
  in if intEnd < 0 || intEnd >= end then false
     else
       let c1 = unsafeIdx cps intEnd
           afterFrac =
             if c1 == 0x2E then
               if intEnd + 1 < end && isDigit (unsafeIdx cps (intEnd + 1)) then
                 scanDigitsBounded cps (intEnd + 2) end
               else -1
             else intEnd
       in if afterFrac < 0 then false
          else if afterFrac == end then c1 == 0x2E
          else
            let ec = unsafeIdx cps afterFrac
            in if ec == 0x65 || ec == 0x45 then
                 let ep0 = afterFrac + 1
                 in if ep0 >= end then false
                    else
                      let ec1 = unsafeIdx cps ep0
                          ep1 = if ec1 == 0x2D || ec1 == 0x2B then ep0 + 1 else ep0
                      in ep1 < end && isDigit (unsafeIdx cps ep1) && scanDigitsBounded cps (ep1 + 1) end == end
               else false

scanDigitsBounded :: Array Int -> Int -> Int -> Int
scanDigitsBounded cps i end
  | i >= end = i
  | isDigit (unsafeIdx cps i) = scanDigitsBounded cps (i + 1) end
  | otherwise = i

-- | Exact IEEE-754 powers of 10 (0..22), all bit-for-bit exact in binary64.
pow10 :: Int -> Number
pow10 = case _ of
  0 -> 1.0
  1 -> 10.0
  2 -> 100.0
  3 -> 1000.0
  4 -> 10000.0
  5 -> 100000.0
  6 -> 1000000.0
  7 -> 10000000.0
  8 -> 100000000.0
  9 -> 1000000000.0
  10 -> 10000000000.0
  11 -> 100000000000.0
  12 -> 1000000000000.0
  13 -> 10000000000000.0
  14 -> 100000000000000.0
  15 -> 1000000000000000.0
  16 -> 10000000000000000.0
  17 -> 100000000000000000.0
  18 -> 1000000000000000000.0
  19 -> 10000000000000000000.0
  20 -> 100000000000000000000.0
  21 -> 1000000000000000000000.0
  22 -> 10000000000000000000000.0
  _ -> 1.0

-- | Clinger's exact IEEE-754 fast float path for simple underscore-free, exponent-free
-- | decimal floats `intPart.fracPart` with <= 15 significant digits and <= 22 fractional digits.
-- | Both mantissa (< 2^50 < 2^53) and 10^fracDigits are exact binary64 doubles, so a single
-- | IEEE-754 division is guaranteed correctly rounded without allocating a String.
-- | Returns `NaN` if the token is not eligible for the fast path.
tryParseSimpleFloatExact :: Array Int -> Int -> Int -> Boolean -> Number
tryParseSimpleFloatExact cps p0 end neg =
  let c0 = unsafeIdx cps p0
  in if c0 == 0x30 then
       if p0 + 2 < end && unsafeIdx cps (p0 + 1) == 0x2E then
         scanFrac (p0 + 2) 0.0 0 0
       else Number.nan
     else if c0 >= 0x31 && c0 <= 0x39 then
       scanInt (p0 + 1) (Int.toNumber (c0 - 48)) 1
     else Number.nan
  where
  scanInt i mant sig
    | i >= end = Number.nan
    | otherwise =
        let c = unsafeIdx cps i
        in if c >= 0x30 && c <= 0x39 then
             if sig >= 15 then Number.nan
             else scanInt (i + 1) (mant * 10.0 + Int.toNumber (c - 48)) (sig + 1)
           else if c == 0x2E && i + 1 < end then
             scanFrac (i + 1) mant sig 0
           else Number.nan
  scanFrac i mant sig frac
    | i >= end =
        if frac == 0 || frac > 22 then Number.nan
        else
          let v = mant / pow10 frac
          in if neg then negate v else v
    | otherwise =
        let c = unsafeIdx cps i
        in if c >= 0x30 && c <= 0x39 then
             let nextSig = if sig == 0 && c == 0x30 then 0 else sig + 1
             in if nextSig > 15 || frac >= 22 then Number.nan
                else scanFrac (i + 1) (mant * 10.0 + Int.toNumber (c - 48)) nextSig (frac + 1)
           else Number.nan

-- | Parse a signed or unsigned decimal integer or floating-point literal.
parseDecimalIntOrFloat :: Array Int -> Int -> Int -> PRes TomlValue
parseDecimalIntOrFloat cps len start =
  let end = scanTokenEnd cps len start
      c0 = unsafeIdx cps start
      { neg, p0 } =
        if c0 == 0x2D then { neg: true, p0: start + 1 }
        else if c0 == 0x2B then { neg: false, p0: start + 1 }
        else { neg: false, p0: start }
      n = end - p0
  in if n <= 0 then errAt cps start "Invalid numeric literal"
     else
       let firstD = unsafeIdx cps p0
       in if n == 1 && firstD >= 0x30 && firstD <= 0x39 then
            let v = firstD - 48
            in Right { val: TomlInt (Int64.fromInt (if neg then negate v else v)), pos: end }
          else if n <= 9 && firstD >= 0x31 && firstD <= 0x39 then
            let fastVal = scanFastDecInt cps (p0 + 1) end (firstD - 48)
            in if fastVal >= 0 then
                 Right { val: TomlInt (Int64.fromInt (if neg then negate fastVal else fastVal)), pos: end }
               else
                 let fastFlt = tryParseSimpleFloatExact cps p0 end neg
                 in if not (Number.isNaN fastFlt) then
                      Right { val: TomlFloat fastFlt, pos: end }
                    else if isSimpleFloatNoUs cps p0 end then
                      let rawStr = asciiSliceToString cps (if c0 == 0x2B then p0 else start) end
                      in case Number.fromString rawStr of
                           Just x -> Right { val: TomlFloat x, pos: end }
                           Nothing -> Right { val: TomlFloat (if neg then negate Number.infinity else Number.infinity), pos: end }
                    else
                      parseDecimalSlow cps len start p0 end neg
          else
            let fastFlt = tryParseSimpleFloatExact cps p0 end neg
            in if not (Number.isNaN fastFlt) then
                 Right { val: TomlFloat fastFlt, pos: end }
               else if isSimpleFloatNoUs cps p0 end then
                 let rawStr = asciiSliceToString cps (if c0 == 0x2B then p0 else start) end
                 in case Number.fromString rawStr of
                      Just x -> Right { val: TomlFloat x, pos: end }
                      Nothing -> Right { val: TomlFloat (if neg then negate Number.infinity else Number.infinity), pos: end }
               else
                 parseDecimalSlow cps len start p0 end neg

parseDecimalSlow :: Array Int -> Int -> Int -> Int -> Int -> Boolean -> PRes TomlValue
parseDecimalSlow cps len start p0 end neg = do
  intPart <- scanDecIntPart cps len p0 end
  if intPart.pos == end then
    case Int64.parseWithBase neg 10 intPart.digits of
      Nothing -> errAt cps start "Integer literal out of signed 64-bit range"
      Just n -> Right { val: TomlInt n, pos: end }
  else do
    let nextC = at cps len intPart.pos
    if nextC /= 0x2E && nextC /= 0x65 && nextC /= 0x45 then
      errAt cps intPart.pos "Invalid character in numeric literal"
    else do
      fracRes <-
        if nextC == 0x2E then do
          r <- scanDecDigitSeq cps len (intPart.pos + 1) end
          Right { digits: Just r.digits, pos: r.pos }
        else
          Right { digits: Nothing, pos: intPart.pos }
      expRes <-
        if fracRes.pos < end then
          let ec = at cps len fracRes.pos
          in if ec == 0x65 || ec == 0x45 then do
               let ep0 = fracRes.pos + 1
               let ec1 = at cps len ep0
               let { expSign, ep1 } =
                     if ec1 == 0x2D then { expSign: "-", ep1: ep0 + 1 }
                     else if ec1 == 0x2B then { expSign: "+", ep1: ep0 + 1 }
                     else { expSign: "", ep1: ep0 }
               r <- scanDecDigitSeq cps len ep1 end
               Right { expStr: Just ("e" <> expSign <> digitsToStr r.digits), pos: r.pos }
             else
               errAt cps fracRes.pos "Invalid character in float literal"
        else
          Right { expStr: Nothing, pos: fracRes.pos }
      if expRes.pos /= end then
        errAt cps expRes.pos "Trailing characters in float literal"
      else do
        let numStr =
              (if neg then "-" else "")
                <> digitsToStr intPart.digits
                <> (case fracRes.digits of
                      Nothing -> ""
                      Just fd -> "." <> digitsToStr fd)
                <> fromMaybe "" expRes.expStr
        case Number.fromString numStr of
          Just x -> Right { val: TomlFloat x, pos: end }
          Nothing ->
            let x = if neg then negate Number.infinity else Number.infinity
            in Right { val: TomlFloat x, pos: end }

digitsToStr :: Array Int -> String
digitsToStr ds = codePointsToString (map (_ + 48) ds)

-- | Scan dec-int = '0' / (digit1-9 *(digit / '_' digit))
scanDecIntPart :: Array Int -> Int -> Int -> Int -> Either TomlError { digits :: Array Int, pos :: Int }
scanDecIntPart cps len start end =
  let c0 = at cps len start
  in if c0 == 0x30 then
       let c1 = if start + 1 < end then at cps len (start + 1) else -1
       in if isDigit c1 || c1 == 0x5F then
            errAt cps (start + 1) "Leading zeros are not allowed in decimal numbers"
          else
            Right { digits: [ 0 ], pos: start + 1 }
     else if c0 >= 0x31 && c0 <= 0x39 then
       go (start + 1) false [ c0 - 48 ]
     else
       errAt cps start "Expected digit in numeric literal"
  where
  go i prevUs acc
    | i >= end =
        if prevUs then errAt cps (i - 1) "Trailing underscore in numeric literal"
        else Right { digits: acc, pos: i }
    | otherwise =
        let c = at cps len i
        in if isDigit c then go (i + 1) false (Array.snoc acc (c - 48))
           else if c == 0x5F then
             if prevUs then errAt cps i "Consecutive underscores in numeric literal"
             else go (i + 1) true acc
           else if prevUs then errAt cps (i - 1) "Underscore must be surrounded by digits"
           else Right { digits: acc, pos: i }

-- | Scan zero-prefixable-int = DIGIT *(DIGIT / '_' DIGIT) (used in fractional part and exponent)
scanDecDigitSeq :: Array Int -> Int -> Int -> Int -> Either TomlError { digits :: Array Int, pos :: Int }
scanDecDigitSeq cps len start end =
  if start >= end || not (isDigit (at cps len start)) then
    errAt cps start "Expected digit"
  else
    go (start + 1) false [ at cps len start - 48 ]
  where
  go i prevUs acc
    | i >= end =
        if prevUs then errAt cps (i - 1) "Trailing underscore in float literal"
        else Right { digits: acc, pos: i }
    | otherwise =
        let c = at cps len i
        in if isDigit c then go (i + 1) false (Array.snoc acc (c - 48))
           else if c == 0x5F then
             if prevUs then errAt cps i "Consecutive underscores in float literal"
             else go (i + 1) true acc
           else if prevUs then errAt cps (i - 1) "Underscore must be surrounded by digits"
           else Right { digits: acc, pos: i }

-- | Parse fixed-width decimal digits for RFC 3339 date/time fields (returns -1 on invalid).
parseDigitsN :: Array Int -> Int -> Int -> Int -> Int
parseDigitsN cps len start count = go 0 0
  where
  go k acc
    | k >= count = acc
    | otherwise =
        let c = at cps len (start + k)
        in if isDigit c then go (k + 1) (acc * 10 + (c - 48))
           else -1

parseDatePart :: Array Int -> Int -> Int -> Either TomlError TomlDate
parseDatePart cps len i =
  if at cps len (i + 4) /= 0x2D || at cps len (i + 7) /= 0x2D then
    errAt cps i "Invalid date format (expected YYYY-MM-DD)"
  else
    let y = parseDigitsN cps len i 4
        m = parseDigitsN cps len (i + 5) 2
        d = parseDigitsN cps len (i + 8) 2
    in if y < 0 || m < 0 || d < 0 then errAt cps i "Invalid digits in date"
       else if m < 1 || m > 12 then errAt cps (i + 5) "Month out of range (01-12)"
       else if d < 1 || d > daysInMonth y m then errAt cps (i + 8) "Day out of range for month/year"
       else Right (TomlDate { year: y, month: m, day: d })

parseTimePart :: Array Int -> Int -> Int -> PRes TomlTime
parseTimePart cps len i =
  if i + 8 > len || at cps len (i + 2) /= 0x3A || at cps len (i + 5) /= 0x3A then
    errAt cps i "Invalid time format (expected HH:MM:SS)"
  else
    let h = parseDigitsN cps len i 2
        mi = parseDigitsN cps len (i + 3) 2
        sec = parseDigitsN cps len (i + 6) 2
    in if h < 0 || mi < 0 || sec < 0 then errAt cps i "Invalid digits in time"
       else if h > 23 then errAt cps i "Hour out of range (00-23)"
       else if mi > 59 then errAt cps (i + 3) "Minute out of range (00-59)"
       else if sec > 59 then errAt cps (i + 6) "Second out of range (00-59)"
       else if at cps len (i + 8) == 0x2E then
         let endFrac = scanDigitsOnly cps len (i + 9)
         in if endFrac == i + 9 then errAt cps (i + 8) "Expected at least one digit after decimal point in time"
            else
              let fracLen = min 9 (endFrac - (i + 9))
                  fracStr = asciiSliceToString cps (i + 9) (i + 9 + fracLen)
              in Right { val: TomlTime { hour: h, minute: mi, second: sec, frac: fracStr }, pos: endFrac }
       else
         Right { val: TomlTime { hour: h, minute: mi, second: sec, frac: "" }, pos: i + 8 }

scanDigitsOnly :: Array Int -> Int -> Int -> Int
scanDigitsOnly cps len i
  | i >= len = i
  | isDigit (unsafeIdx cps i) = scanDigitsOnly cps len (i + 1)
  | otherwise = i

parseLocalTimeNode :: Array Int -> Int -> Int -> PRes TomlValue
parseLocalTimeNode cps len i = do
  tr <- parseTimePart cps len i
  if isValueDelim (at cps len tr.pos) then
    Right { val: TomlLocalTime tr.val, pos: tr.pos }
  else
    errAt cps tr.pos "Unexpected trailing characters after local time"

parseDateOrDateTimeNode :: Array Int -> Int -> Int -> PRes TomlValue
parseDateOrDateTimeNode cps len i = do
  d <- parseDatePart cps len i
  let pDateEnd = i + 10
  let sep = at cps len pDateEnd
  let hasTime =
        (sep == 0x54 || sep == 0x74)
          || (sep == 0x20 && isDigit (at cps len (pDateEnd + 1)))
  if not hasTime then
    if isValueDelim sep then
      Right { val: TomlLocalDate d, pos: pDateEnd }
    else
      errAt cps pDateEnd "Unexpected character after local date"
  else do
    tr <- parseTimePart cps len (pDateEnd + 1)
    let pTimeEnd = tr.pos
    let oc = at cps len pTimeEnd
    if oc == 0x5A || oc == 0x7A then
      if isValueDelim (at cps len (pTimeEnd + 1)) then
        Right { val: TomlOffsetDateTime d tr.val OffsetUtc, pos: pTimeEnd + 1 }
      else
        errAt cps (pTimeEnd + 1) "Unexpected trailing characters after UTC offset"
    else if oc == 0x2B || oc == 0x2D then
      if pTimeEnd + 6 > len || at cps len (pTimeEnd + 3) /= 0x3A then
        errAt cps pTimeEnd "Invalid timezone offset (expected +HH:MM or -HH:MM)"
      else
        let oh = parseDigitsN cps len (pTimeEnd + 1) 2
            om = parseDigitsN cps len (pTimeEnd + 4) 2
        in if oh < 0 || om < 0 then errAt cps pTimeEnd "Invalid digits in timezone offset"
           else if not (isValidOffset oh om) then
             errAt cps pTimeEnd "Timezone offset out of range"
           else if isValueDelim (at cps len (pTimeEnd + 6)) then
             Right { val: TomlOffsetDateTime d tr.val (OffsetHM (oc == 0x2D) oh om), pos: pTimeEnd + 6 }
           else
             errAt cps (pTimeEnd + 6) "Unexpected trailing characters after timezone offset"
    else if isValueDelim oc then
      Right { val: TomlLocalDateTime d tr.val, pos: pTimeEnd }
    else
      errAt cps pTimeEnd "Unexpected character after local date-time"

-- | Open a standard table header [p1.p2...pk], returning updated root, active path, and active table.
openStdTable
  :: Array Int
  -> Int
  -> TomlTable
  -> MetaNode
  -> Array String
  -> Either TomlError { rootTbl :: TomlTable, rootMeta :: MetaNode, path :: Array PathStep, curTbl :: TomlTable, curMeta :: MetaNode }
openStdTable cps pos rootTbl rootMeta keys =
  let n = Array.length keys
  in if n == 0 then errAt cps pos "Empty table header"
     else if n > maxNestingDepth then errAt cps pos "Maximum nesting depth exceeded in table header"
     else go 0 n rootTbl rootMeta []
  where
  go idx n tbl meta pathAcc =
    let k = unsafeIdx keys idx
    in case meta of
      MetaTable kind mm ->
        if idx == n - 1 then
          case Map.lookup k tbl of
            Nothing ->
              let childTbl = Map.empty
                  childMeta = MetaTable TkExplicit Map.empty
              in Right
                   { rootTbl: Map.insert k (TomlTable childTbl) tbl
                   , rootMeta: MetaTable kind (Map.insert k childMeta mm)
                   , path: Array.snoc pathAcc (StepKey k)
                   , curTbl: childTbl
                   , curMeta: childMeta
                   }
            Just (TomlTable subTbl) ->
              case Map.lookup k mm of
                Just (MetaTable TkImplicit subMm) ->
                  let childMeta = MetaTable TkExplicit subMm
                  in Right
                       { rootTbl: tbl
                       , rootMeta: MetaTable kind (Map.insert k childMeta mm)
                       , path: Array.snoc pathAcc (StepKey k)
                       , curTbl: subTbl
                       , curMeta: childMeta
                       }
                Just (MetaTable TkExplicit _) ->
                  errAt cps pos ("Duplicate table definition '" <> k <> "'")
                Just (MetaTable TkDotted _) ->
                  errAt cps pos ("Cannot redefine dotted-key table '" <> k <> "' as standard table")
                _ ->
                  errAt cps pos ("Cannot redefine inline table '" <> k <> "'")
            Just _ ->
              errAt cps pos ("Cannot redefine existing key '" <> k <> "' as table")
        else
          case Map.lookup k tbl of
            Nothing -> do
              res <- go (idx + 1) n Map.empty (MetaTable TkImplicit Map.empty) (Array.snoc pathAcc (StepKey k))
              Right
                { rootTbl: Map.insert k (TomlTable res.rootTbl) tbl
                , rootMeta: MetaTable kind (Map.insert k res.rootMeta mm)
                , path: res.path
                , curTbl: res.curTbl
                , curMeta: res.curMeta
                }
            Just (TomlTable subTbl) ->
              case Map.lookup k mm of
                Just subMeta@(MetaTable _ _) -> do
                  res <- go (idx + 1) n subTbl subMeta (Array.snoc pathAcc (StepKey k))
                  Right
                    { rootTbl: Map.insert k (TomlTable res.rootTbl) tbl
                    , rootMeta: MetaTable kind (Map.insert k res.rootMeta mm)
                    , path: res.path
                    , curTbl: res.curTbl
                    , curMeta: res.curMeta
                    }
                _ ->
                  errAt cps pos ("Cannot extend inline table '" <> k <> "'")
            Just (TomlArray elems) ->
              case Map.lookup k mm of
                Just (MetaTableArray metaElems) ->
                  let lastIdx = Array.length elems - 1
                  in if lastIdx < 0 then errAt cps pos ("Empty array of tables '" <> k <> "'")
                     else
                       case unsafeIdx elems lastIdx of
                         TomlTable lastTbl -> do
                           res <- go (idx + 1) n lastTbl (unsafeIdx metaElems lastIdx) (Array.snoc pathAcc (StepLast k))
                           let elems' = fromMaybe elems (Array.updateAt lastIdx (TomlTable res.rootTbl) elems)
                           let metaElems' = fromMaybe metaElems (Array.updateAt lastIdx res.rootMeta metaElems)
                           Right
                             { rootTbl: Map.insert k (TomlArray elems') tbl
                             , rootMeta: MetaTable kind (Map.insert k (MetaTableArray metaElems') mm)
                             , path: res.path
                             , curTbl: res.curTbl
                             , curMeta: res.curMeta
                             }
                         _ -> errAt cps pos ("Key '" <> k <> "' is not a table")
                _ ->
                  errAt cps pos ("Key '" <> k <> "' is not a table")
            Just _ ->
              errAt cps pos ("Key '" <> k <> "' is not a table")
      _ -> errAt cps pos "Expected table while opening header"

-- | Open an array-of-tables header [[p1.p2...pk]], appending a new table element.
openArrayTable
  :: Array Int
  -> Int
  -> TomlTable
  -> MetaNode
  -> Array String
  -> Either TomlError { rootTbl :: TomlTable, rootMeta :: MetaNode, path :: Array PathStep, curTbl :: TomlTable, curMeta :: MetaNode }
openArrayTable cps pos rootTbl rootMeta keys =
  let n = Array.length keys
  in if n == 0 then errAt cps pos "Empty array-of-tables header"
     else if n > maxNestingDepth then errAt cps pos "Maximum nesting depth exceeded in array-of-tables header"
     else go 0 n rootTbl rootMeta []
  where
  go idx n tbl meta pathAcc =
    let k = unsafeIdx keys idx
    in case meta of
      MetaTable kind mm ->
        if idx == n - 1 then
          let newChildTbl = Map.empty
              newChildMeta = MetaTable TkExplicit Map.empty
          in case Map.lookup k tbl of
            Nothing ->
              Right
                { rootTbl: Map.insert k (TomlArray [ TomlTable newChildTbl ]) tbl
                , rootMeta: MetaTable kind (Map.insert k (MetaTableArray [ newChildMeta ]) mm)
                , path: Array.snoc pathAcc (StepLast k)
                , curTbl: newChildTbl
                , curMeta: newChildMeta
                }
            Just (TomlArray elems) ->
              case Map.lookup k mm of
                Just (MetaTableArray metaElems) ->
                  Right
                    { rootTbl: Map.insert k (TomlArray (Array.snoc elems (TomlTable newChildTbl))) tbl
                    , rootMeta: MetaTable kind (Map.insert k (MetaTableArray (Array.snoc metaElems newChildMeta)) mm)
                    , path: Array.snoc pathAcc (StepLast k)
                    , curTbl: newChildTbl
                    , curMeta: newChildMeta
                    }
                _ ->
                  errAt cps pos ("Cannot append array-of-tables to static array '" <> k <> "'")
            Just _ ->
              errAt cps pos ("Cannot redefine existing key '" <> k <> "' as array of tables")
        else
          case Map.lookup k tbl of
            Nothing -> do
              res <- go (idx + 1) n Map.empty (MetaTable TkImplicit Map.empty) (Array.snoc pathAcc (StepKey k))
              Right
                { rootTbl: Map.insert k (TomlTable res.rootTbl) tbl
                , rootMeta: MetaTable kind (Map.insert k res.rootMeta mm)
                , path: res.path
                , curTbl: res.curTbl
                , curMeta: res.curMeta
                }
            Just (TomlTable subTbl) ->
              case Map.lookup k mm of
                Just subMeta@(MetaTable _ _) -> do
                  res <- go (idx + 1) n subTbl subMeta (Array.snoc pathAcc (StepKey k))
                  Right
                    { rootTbl: Map.insert k (TomlTable res.rootTbl) tbl
                    , rootMeta: MetaTable kind (Map.insert k res.rootMeta mm)
                    , path: res.path
                    , curTbl: res.curTbl
                    , curMeta: res.curMeta
                    }
                _ ->
                  errAt cps pos ("Cannot extend inline table '" <> k <> "'")
            Just (TomlArray elems) ->
              case Map.lookup k mm of
                Just (MetaTableArray metaElems) ->
                  let lastIdx = Array.length elems - 1
                  in if lastIdx < 0 then errAt cps pos ("Empty array of tables '" <> k <> "'")
                     else
                       case unsafeIdx elems lastIdx of
                         TomlTable lastTbl -> do
                           res <- go (idx + 1) n lastTbl (unsafeIdx metaElems lastIdx) (Array.snoc pathAcc (StepLast k))
                           let elems' = fromMaybe elems (Array.updateAt lastIdx (TomlTable res.rootTbl) elems)
                           let metaElems' = fromMaybe metaElems (Array.updateAt lastIdx res.rootMeta metaElems)
                           Right
                             { rootTbl: Map.insert k (TomlArray elems') tbl
                             , rootMeta: MetaTable kind (Map.insert k (MetaTableArray metaElems') mm)
                             , path: res.path
                             , curTbl: res.curTbl
                             , curMeta: res.curMeta
                             }
                         _ -> errAt cps pos ("Key '" <> k <> "' is not a table")
                _ ->
                  errAt cps pos ("Key '" <> k <> "' is not a table")
            Just _ ->
              errAt cps pos ("Key '" <> k <> "' is not a table")
      _ -> errAt cps pos "Expected table while opening array-of-tables header"

-- | Fast single-key insertion directly into the active `TomlTable` (never touches `MetaNode`).
insertSingleKey :: Array Int -> Int -> TomlTable -> String -> TomlValue -> Either TomlError TomlTable
insertSingleKey cps pos tbl k val =
  case Map.lookup k tbl of
    Just _ -> errAt cps pos ("Duplicate key '" <> k <> "'")
    Nothing -> Right (Map.insert k val tbl)

-- | Insert a dotted key `k1.k2...km = val` directly into the currently active table.
insertIntoCurrentTable
  :: Array Int
  -> Int
  -> TomlTable
  -> MetaNode
  -> Array String
  -> TomlValue
  -> Either TomlError { tbl :: TomlTable, meta :: MetaNode }
insertIntoCurrentTable cps pos rootTbl rootMeta keys val =
  let n = Array.length keys
  in if n == 0 then errAt cps pos "Empty key"
     else if n > maxNestingDepth then errAt cps pos "Maximum nesting depth exceeded in key path"
     else go 0 n rootTbl rootMeta
  where
  go idx n tbl meta =
    let k = unsafeIdx keys idx
    in case meta of
      MetaTable kind mm ->
        if idx == n - 1 then
          case Map.lookup k tbl of
            Just _ -> errAt cps pos ("Duplicate key '" <> k <> "'")
            Nothing -> Right { tbl: Map.insert k val tbl, meta }
        else
          case Map.lookup k tbl of
            Nothing -> do
              subRes <- go (idx + 1) n Map.empty (MetaTable TkDotted Map.empty)
              Right
                { tbl: Map.insert k (TomlTable subRes.tbl) tbl
                , meta: MetaTable kind (Map.insert k subRes.meta mm)
                }
            Just (TomlTable subTbl) ->
              case Map.lookup k mm of
                Just subMeta@(MetaTable TkDotted _) -> do
                  subRes <- go (idx + 1) n subTbl subMeta
                  Right
                    { tbl: Map.insert k (TomlTable subRes.tbl) tbl
                    , meta: MetaTable kind (Map.insert k subRes.meta mm)
                    }
                Just (MetaTable TkImplicit subMm) -> do
                  subRes <- go (idx + 1) n subTbl (MetaTable TkDotted subMm)
                  Right
                    { tbl: Map.insert k (TomlTable subRes.tbl) tbl
                    , meta: MetaTable kind (Map.insert k subRes.meta mm)
                    }
                Just (MetaTable TkExplicit _) ->
                  errAt cps pos ("Cannot add keys via dotted key to explicitly defined table '" <> k <> "'")
                _ ->
                  errAt cps pos ("Cannot modify inline table '" <> k <> "' via dotted key")
            Just _ ->
              errAt cps pos ("Cannot define dotted key under non-table key '" <> k <> "'")
      _ -> errAt cps pos "Expected table when inserting key"
