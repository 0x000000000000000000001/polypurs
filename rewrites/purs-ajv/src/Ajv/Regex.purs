module Ajv.Regex
  ( CompiledRegex
  , compileRegex
  , matchRegex
  , matchRegexPacked
  , matchRegexBytes
  , matchRegexPackedKey
  , matchRegexStr
  , matchRegexKey
  , packRegexToInts
  , packRegexToIntsWithBase
  , regexLenBounds
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

-- ============================================================================
-- Pure-PureScript ECMA-262 Regex Engine for JSON Schema Draft-07
--
-- Execution plans (chosen automatically at schema compile time):
-- 1. RAllAsciiClass: zero-alloc ASCII whole-string class check via pre-built predicate
-- 2. RDfa: flat positional equivalence-classed DFA (unboxed Int arrays, O(L) pass)
-- 3. RExact / RPrefix / RContains: zero-alloc native literal checks
-- 4. RNfa: linear-time Thompson NFA simulation (O(L * S), ReDoS-proof fallback)
-- ============================================================================

data CharMatcher
  = CMAny
  | CMTrueAny
  | CMChar Int
  | CMClass Boolean (Array Int) (Array Int)

data RegexAst
  = REmpty
  | RMatch CharMatcher
  | RAnchorStart
  | RAnchorEnd
  | RWordBound
  | RNotWordBound
  | RSeq (Array RegexAst)
  | RAlt (Array RegexAst)
  | RRepeat RegexAst Int Int

data NfaInst
  = IChar CharMatcher Int
  | ISplit Int Int
  | IJmp Int
  | IAnchorStart Int
  | IAnchorEnd Int
  | IWordBound Int
  | INotWordBound Int
  | IMatch

-- | Flat positional CompiledRegex constructors (<= 8 fields for zero-overhead codegen).
-- | RDfa: classMap, trans, accept, stride, ancEnd(1/0), minL, maxL, nonAsciiMeta[nonAsciiCls, lineSepCls, nonAsciiSpaceCls]
data CompiledRegex
  = RDfa (Array Int) (Array Int) (Array Int) Int Int Int Int (Array Int)
  | RFixedAsciiSwar (Array Int) Int
  | RPrefixSingleRangeSwar Int Int Int Int Int Int Int Int
  | RRunDelimRun (Array Int)
  | RDelimSplit (Array Int) (Array Int)
  | RAllAsciiClass (Array Int) Int Int
  | RPrefixAsciiClass String Int (Array Int) (Array Int) Int Int
  | RLeadAsciiClass (Array Int) (Array Int) Int Int
  | RExact String Int
  | RPrefix String Int
  | RContains String Int
  | RNfa (Array NfaInst) Int Boolean Int Int
  | RAlwaysTrue
  | RAlwaysFalse

-- ============================================================================
-- Character Predicate Evaluation
-- ============================================================================

isWordCp :: Int -> Boolean
isWordCp cp =
  (cp >= 0x30 && cp <= 0x39)
    || (cp >= 0x41 && cp <= 0x5A)
    || (cp >= 0x61 && cp <= 0x7A)
    || cp == 0x5F

isSpaceCp :: Int -> Boolean
isSpaceCp cp =
  cp == 0x20
    || (cp >= 0x09 && cp <= 0x0D)
    || cp == 0xA0
    || cp == 0x1680
    || (cp >= 0x2000 && cp <= 0x200A)
    || cp == 0x2028
    || cp == 0x2029
    || cp == 0x202F
    || cp == 0x205F
    || cp == 0x3000
    || cp == 0xFEFF

isLineTermCp :: Int -> Boolean
isLineTermCp cp = cp == 0x0A || cp == 0x0D || cp == 0x2028 || cp == 0x2029

matchChar :: CharMatcher -> Int -> Boolean
matchChar CMAny cp = not (isLineTermCp cp)
matchChar CMTrueAny _ = true
matchChar (CMChar target) cp = cp == target
matchChar (CMClass neg los his) cp =
  let found = inRanges los his cp (Array.length los) 0
  in if neg then not found else found

inRanges :: Array Int -> Array Int -> Int -> Int -> Int -> Boolean
inRanges los his cp len i
  | i >= len = false
  | otherwise =
      let lo = unsafePartial (Array.unsafeIndex los i)
      in if cp < lo then false
         else if cp <= unsafePartial (Array.unsafeIndex his i) then true
         else inRanges los his cp len (i + 1)

isDfaFriendlyMatcher :: CharMatcher -> Boolean
isDfaFriendlyMatcher CMAny = true
isDfaFriendlyMatcher CMTrueAny = true
isDfaFriendlyMatcher (CMChar c) = c < 128
isDfaFriendlyMatcher (CMClass _ los his) =
  let
    n = Array.length los
    go i
      | i >= n = true
      | otherwise =
          let
            lo = unsafePartial (Array.unsafeIndex los i)
            hi = unsafePartial (Array.unsafeIndex his i)
          in if hi < 128 then go (i + 1)
             else if lo == 0xA0 && hi == 0xA0 then go (i + 1)
             else if lo == 0x1680 && hi == 0x1680 then go (i + 1)
             else if lo == 0x2000 && hi == 0x200A then go (i + 1)
             else if lo == 0x2028 && hi == 0x2029 then go (i + 1)
             else if lo == 0x202F && hi == 0x202F then go (i + 1)
             else if lo == 0x205F && hi == 0x205F then go (i + 1)
             else if lo == 0x3000 && hi == 0x3000 then go (i + 1)
             else if lo == 0xFEFF && hi == 0xFEFF then go (i + 1)
             else if lo == 0x3A && hi == 0x10FFFF then go (i + 1)
             else if lo == 0x7B && hi == 0x10FFFF then go (i + 1)
             else if lo == 0x0E && hi == 0x1F then go (i + 1)
             else false
  in go 0

-- ============================================================================
-- Regex Parser (Recursive Descent on CodePoint array)
-- ============================================================================

unsafeCpAt :: Array CodePoint -> Int -> Int
unsafeCpAt arr idx = fromEnum (unsafePartial (Array.unsafeIndex arr idx))

hexDigit :: Int -> Int
hexDigit c
  | c >= 0x30 && c <= 0x39 = c - 0x30
  | c >= 0x61 && c <= 0x66 = c - 0x57
  | c >= 0x41 && c <= 0x46 = c - 0x37
  | otherwise = -1

data ParseRes a
  = POk a Int
  | PErr String

parseRegexAst :: String -> Either String RegexAst
parseRegexAst pat =
  let
    cps = CodePoints.toCodePointArray pat
    len = Array.length cps
  in case parseAlt cps len 0 false of
       POk ast endPos ->
         if endPos /= len then Left ("Unexpected trailing regex char at " <> show endPos)
         else Right ast
       PErr msg -> Left msg

parseAlt :: Array CodePoint -> Int -> Int -> Boolean -> ParseRes RegexAst
parseAlt cps len pos inGroup =
  case parseSeq cps len pos inGroup of
    PErr e -> PErr e
    POk first nextPos ->
      if nextPos < len && unsafeCpAt cps nextPos == 0x7C then
        collectAlts cps len (nextPos + 1) inGroup [first]
      else
        POk first nextPos

collectAlts :: Array CodePoint -> Int -> Int -> Boolean -> Array RegexAst -> ParseRes RegexAst
collectAlts cps len pos inGroup acc =
  case parseSeq cps len pos inGroup of
    PErr e -> PErr e
    POk branch nextPos ->
      let nextAcc = Array.snoc acc branch
      in if nextPos < len && unsafeCpAt cps nextPos == 0x7C then
           collectAlts cps len (nextPos + 1) inGroup nextAcc
         else
           POk (RAlt nextAcc) nextPos

parseSeq :: Array CodePoint -> Int -> Int -> Boolean -> ParseRes RegexAst
parseSeq cps len startPos inGroup = go startPos []
  where
  go pos acc
    | pos >= len = finishSeq acc pos
    | otherwise =
        let c = unsafeCpAt cps pos
        in if c == 0x7C then finishSeq acc pos
           else if c == 0x29 && inGroup then finishSeq acc pos
           else
             case parseAtom cps len pos of
               PErr e -> PErr e
               POk atom afterAtom ->
                 case parseQuantifier cps len afterAtom atom of
                   PErr e -> PErr e
                   POk item afterQuant -> go afterQuant (Array.snoc acc item)

  finishSeq items pos =
    case Array.length items of
      0 -> POk REmpty pos
      1 -> POk (unsafePartial (Array.unsafeIndex items 0)) pos
      _ -> POk (RSeq items) pos

parseAtom :: Array CodePoint -> Int -> Int -> ParseRes RegexAst
parseAtom cps len pos =
  let c = unsafeCpAt cps pos
  in case c of
       0x5E -> POk RAnchorStart (pos + 1)
       0x24 -> POk RAnchorEnd (pos + 1)
       0x2E -> POk (RMatch CMAny) (pos + 1)
       0x28 ->
         let
           p1 = pos + 1
           pBody =
             if p1 + 1 < len && unsafeCpAt cps p1 == 0x3F && unsafeCpAt cps (p1 + 1) == 0x3A then
               p1 + 2
             else p1
         in case parseAlt cps len pBody true of
              PErr e -> PErr e
              POk inner endPos ->
                if endPos < len && unsafeCpAt cps endPos == 0x29 then
                  POk inner (endPos + 1)
                else
                  PErr ("Unclosed '(' at " <> show pos)
       0x5B -> parseCharClass cps len (pos + 1)
       0x5C -> parseEscapeAtom cps len (pos + 1)
       0x2A -> PErr ("Unexpected '*' at " <> show pos)
       0x2B -> PErr ("Unexpected '+' at " <> show pos)
       0x3F -> PErr ("Unexpected '?' at " <> show pos)
       _ -> POk (RMatch (CMChar c)) (pos + 1)

parseQuantifier :: Array CodePoint -> Int -> Int -> RegexAst -> ParseRes RegexAst
parseQuantifier cps len pos atom
  | pos >= len = POk atom pos
  | otherwise =
      let c = unsafeCpAt cps pos
      in case c of
           0x2A -> POk (RRepeat atom 0 (-1)) (skipLazy cps len (pos + 1))
           0x2B -> POk (RRepeat atom 1 (-1)) (skipLazy cps len (pos + 1))
           0x3F -> POk (RRepeat atom 0 1) (skipLazy cps len (pos + 1))
           0x7B ->
             case tryParseBraceQuant cps len (pos + 1) of
               Nothing -> POk atom pos
               Just (Tuple (Tuple lo hi) afterBrace) ->
                 if hi >= 0 && hi < lo then
                   PErr ("Invalid quantifier range at " <> show pos)
                 else
                   POk (RRepeat atom lo hi) (skipLazy cps len afterBrace)
           _ -> POk atom pos

skipLazy :: Array CodePoint -> Int -> Int -> Int
skipLazy cps len pos =
  if pos < len && unsafeCpAt cps pos == 0x3F then pos + 1 else pos

tryParseBraceQuant :: Array CodePoint -> Int -> Int -> Maybe (Tuple (Tuple Int Int) Int)
tryParseBraceQuant cps len start =
  case scanUint cps len start of
    Nothing -> Nothing
    Just (Tuple lo p1) ->
      if p1 >= len then Nothing
      else
        let c1 = unsafeCpAt cps p1
        in if c1 == 0x7D then
             Just (Tuple (Tuple lo lo) (p1 + 1))
           else if c1 == 0x2C then
             let p2 = p1 + 1
             in if p2 < len && unsafeCpAt cps p2 == 0x7D then
                  Just (Tuple (Tuple lo (-1)) (p2 + 1))
                else
                  case scanUint cps len p2 of
                    Nothing -> Nothing
                    Just (Tuple hi p3) ->
                      if p3 < len && unsafeCpAt cps p3 == 0x7D then
                        Just (Tuple (Tuple lo hi) (p3 + 1))
                      else Nothing
           else Nothing

scanUint :: Array CodePoint -> Int -> Int -> Maybe (Tuple Int Int)
scanUint cps len start = go start 0 false
  where
  go pos acc hasAny
    | pos >= len = if hasAny then Just (Tuple acc pos) else Nothing
    | otherwise =
        let c = unsafeCpAt cps pos
        in if c >= 0x30 && c <= 0x39 then
             let next = if acc > 100000 then acc else acc * 10 + (c - 0x30)
             in go (pos + 1) next true
           else if hasAny then Just (Tuple acc pos)
           else Nothing

digitRanges :: Array (Tuple Int Int)
digitRanges = [Tuple 0x30 0x39]

nonDigitRanges :: Array (Tuple Int Int)
nonDigitRanges = [Tuple 0x00 0x2F, Tuple 0x3A 0x10FFFF]

wordRanges :: Array (Tuple Int Int)
wordRanges = [Tuple 0x30 0x39, Tuple 0x41 0x5A, Tuple 0x5F 0x5F, Tuple 0x61 0x7A]

nonWordRanges :: Array (Tuple Int Int)
nonWordRanges =
  [ Tuple 0x00 0x2F
  , Tuple 0x3A 0x40
  , Tuple 0x5B 0x5E
  , Tuple 0x60 0x60
  , Tuple 0x7B 0x10FFFF
  ]

spaceRanges :: Array (Tuple Int Int)
spaceRanges =
  [ Tuple 0x09 0x0D
  , Tuple 0x20 0x20
  , Tuple 0xA0 0xA0
  , Tuple 0x1680 0x1680
  , Tuple 0x2000 0x200A
  , Tuple 0x2028 0x2029
  , Tuple 0x202F 0x202F
  , Tuple 0x205F 0x205F
  , Tuple 0x3000 0x3000
  , Tuple 0xFEFF 0xFEFF
  ]

nonSpaceRanges :: Array (Tuple Int Int)
nonSpaceRanges = complementRanges spaceRanges

complementRanges :: Array (Tuple Int Int) -> Array (Tuple Int Int)
complementRanges sorted = ST.run do
  out <- STArray.new
  curRef <- STRef.new 0
  let n = Array.length sorted
  ST.for 0 n \i -> do
    let Tuple lo hi = unsafePartial (Array.unsafeIndex sorted i)
    cur <- STRef.read curRef
    when (cur < lo) (void (STArray.push (Tuple cur (lo - 1)) out))
    when (hi + 1 > cur) (void (STRef.write (hi + 1) curRef))
  cur <- STRef.read curRef
  when (cur <= 0x10FFFF) (void (STArray.push (Tuple cur 0x10FFFF) out))
  STArray.unsafeFreeze out

mkClass :: Boolean -> Array (Tuple Int Int) -> CharMatcher
mkClass neg raw = splitRanges neg (sortAndMergeRanges raw)

splitRanges :: Boolean -> Array (Tuple Int Int) -> CharMatcher
splitRanges neg pairs = ST.run do
  let n = Array.length pairs
  los <- STArray.new
  his <- STArray.new
  ST.for 0 n \i -> do
    let Tuple lo hi = unsafePartial (Array.unsafeIndex pairs i)
    void (STArray.push lo los)
    void (STArray.push hi his)
  fl <- STArray.unsafeFreeze los
  fh <- STArray.unsafeFreeze his
  pure (CMClass neg fl fh)

sortAndMergeRanges :: Array (Tuple Int Int) -> Array (Tuple Int Int)
sortAndMergeRanges raw =
  let n = Array.length raw
  in if n <= 1 then raw
     else ST.run do
       let sorted = Array.sortBy (\(Tuple a _) (Tuple b _) -> compare a b) raw
       out <- STArray.new
       let Tuple lo0 hi0 = unsafePartial (Array.unsafeIndex sorted 0)
       curLoRef <- STRef.new lo0
       curHiRef <- STRef.new hi0
       ST.for 1 n \i -> do
         let Tuple lo hi = unsafePartial (Array.unsafeIndex sorted i)
         curHi <- STRef.read curHiRef
         if lo <= curHi + 1 then
           when (hi > curHi) (void (STRef.write hi curHiRef))
         else do
           curLo <- STRef.read curLoRef
           void (STArray.push (Tuple curLo curHi) out)
           void (STRef.write lo curLoRef)
           void (STRef.write hi curHiRef)
       lastLo <- STRef.read curLoRef
       lastHi <- STRef.read curHiRef
       void (STArray.push (Tuple lastLo lastHi) out)
       STArray.unsafeFreeze out

unsafePeekST :: forall r a. STArray r a -> Int -> ST.ST r a
unsafePeekST arr idx = do
  m <- STArray.peek idx arr
  pure (unsafePartial (case m of Just x -> x))

parseEscapeAtom :: Array CodePoint -> Int -> Int -> ParseRes RegexAst
parseEscapeAtom cps len pos
  | pos >= len = PErr "Trailing backslash in regex"
  | otherwise =
      let c = unsafeCpAt cps pos
      in case c of
           0x64 -> POk (RMatch (mkClass false digitRanges)) (pos + 1)
           0x44 -> POk (RMatch (mkClass true digitRanges)) (pos + 1)
           0x77 -> POk (RMatch (mkClass false wordRanges)) (pos + 1)
           0x57 -> POk (RMatch (mkClass true wordRanges)) (pos + 1)
           0x73 -> POk (RMatch (mkClass false spaceRanges)) (pos + 1)
           0x53 -> POk (RMatch (mkClass true spaceRanges)) (pos + 1)
           0x62 -> POk RWordBound (pos + 1)
           0x42 -> POk RNotWordBound (pos + 1)
           _ ->
             case parseEscapeChar cps len pos of
               PErr e -> PErr e
               POk cp nextPos -> POk (RMatch (CMChar cp)) nextPos

parseEscapeChar :: Array CodePoint -> Int -> Int -> ParseRes Int
parseEscapeChar cps len pos
  | pos >= len = PErr "Trailing backslash in regex"
  | otherwise =
      let c = unsafeCpAt cps pos
      in case c of
           0x6E -> POk 0x0A (pos + 1)
           0x72 -> POk 0x0D (pos + 1)
           0x74 -> POk 0x09 (pos + 1)
           0x66 -> POk 0x0C (pos + 1)
           0x76 -> POk 0x0B (pos + 1)
           0x30 -> POk 0x00 (pos + 1)
           0x78 ->
             if pos + 3 <= len then
               let
                 h0 = hexDigit (unsafeCpAt cps (pos + 1))
                 h1 = hexDigit (unsafeCpAt cps (pos + 2))
               in if h0 >= 0 && h1 >= 0 then POk (h0 * 16 + h1) (pos + 3)
                  else POk c (pos + 1)
             else POk c (pos + 1)
           0x75 ->
             if pos + 2 < len && unsafeCpAt cps (pos + 1) == 0x7B then
               parseUnicodeBrace cps len (pos + 2) 0 false
             else if pos + 5 <= len then
               let
                 h0 = hexDigit (unsafeCpAt cps (pos + 1))
                 h1 = hexDigit (unsafeCpAt cps (pos + 2))
                 h2 = hexDigit (unsafeCpAt cps (pos + 3))
                 h3 = hexDigit (unsafeCpAt cps (pos + 4))
               in if h0 >= 0 && h1 >= 0 && h2 >= 0 && h3 >= 0 then
                    POk (h0 * 4096 + h1 * 256 + h2 * 16 + h3) (pos + 5)
                  else POk c (pos + 1)
             else POk c (pos + 1)
           _ -> POk c (pos + 1)

parseUnicodeBrace :: Array CodePoint -> Int -> Int -> Int -> Boolean -> ParseRes Int
parseUnicodeBrace cps len startPos _ _ = ST.run do
  posRef <- STRef.new startPos
  accRef <- STRef.new 0
  hasRef <- STRef.new false
  resRef <- STRef.new (Nothing :: Maybe (ParseRes Int))
  ST.while
    (map isNothing (STRef.read resRef))
    ( do
        pos <- STRef.read posRef
        if pos >= len then
          void (STRef.write (Just (PErr "Unclosed \\u{...}")) resRef)
        else do
          let c = unsafeCpAt cps pos
          if c == 0x7D then do
            hasAny <- STRef.read hasRef
            acc <- STRef.read accRef
            if hasAny && acc <= 0x10FFFF then
              void (STRef.write (Just (POk acc (pos + 1))) resRef)
            else
              void (STRef.write (Just (PErr "Invalid \\u{...} code point")) resRef)
          else do
            let h = hexDigit c
            if h < 0 then
              void (STRef.write (Just (PErr "Invalid hex in \\u{...}")) resRef)
            else do
              acc <- STRef.read accRef
              void (STRef.write (acc * 16 + h) accRef)
              void (STRef.write true hasRef)
              void (STRef.write (pos + 1) posRef)
    )
  mRes <- STRef.read resRef
  pure case mRes of
    Just r -> r
    Nothing -> PErr "Unclosed \\u{...}"

data ClassAtom
  = CASingle Int
  | CARanges (Array (Tuple Int Int))

parseClassItem :: Array CodePoint -> Int -> Int -> ParseRes ClassAtom
parseClassItem cps len pos =
  let c = unsafeCpAt cps pos
  in if c == 0x5C then
       if pos + 1 >= len then PErr "Trailing backslash in character class"
       else
         let e = unsafeCpAt cps (pos + 1)
         in case e of
              0x64 -> POk (CARanges digitRanges) (pos + 2)
              0x44 -> POk (CARanges nonDigitRanges) (pos + 2)
              0x77 -> POk (CARanges wordRanges) (pos + 2)
              0x57 -> POk (CARanges nonWordRanges) (pos + 2)
              0x73 -> POk (CARanges spaceRanges) (pos + 2)
              0x53 -> POk (CARanges nonSpaceRanges) (pos + 2)
              0x62 -> POk (CASingle 0x08) (pos + 2)
              _ ->
                case parseEscapeChar cps len (pos + 1) of
                  PErr err -> PErr err
                  POk cp nextPos -> POk (CASingle cp) nextPos
     else POk (CASingle c) (pos + 1)

parseCharClass :: Array CodePoint -> Int -> Int -> ParseRes RegexAst
parseCharClass cps len startPos =
  go p0 []
  where
  neg = startPos < len && unsafeCpAt cps startPos == 0x5E
  p0 = if neg then startPos + 1 else startPos
  go pos acc
    | pos >= len = PErr "Unclosed '[' in regex"
    | unsafeCpAt cps pos == 0x5D =
        POk (RMatch (mkClass neg acc)) (pos + 1)
    | otherwise =
        case parseClassItem cps len pos of
          PErr e -> PErr e
          POk item p1 ->
            case item of
              CARanges rs -> go p1 (acc <> rs)
              CASingle lo ->
                if p1 + 1 < len && unsafeCpAt cps p1 == 0x2D && unsafeCpAt cps (p1 + 1) /= 0x5D then
                  case parseClassItem cps len (p1 + 1) of
                    PErr e -> PErr e
                    POk item2 p2 ->
                      case item2 of
                        CASingle hi ->
                          if hi < lo then PErr "Invalid character class range"
                          else go p2 (Array.snoc acc (Tuple lo hi))
                        CARanges rs ->
                          go p2 (Array.snoc (Array.snoc acc (Tuple lo lo)) (Tuple 0x2D 0x2D) <> rs)
                else
                  go p1 (Array.snoc acc (Tuple lo lo))

-- ============================================================================
-- Static AST Analysis
-- ============================================================================

stripOuterAnchors :: RegexAst -> { ast :: RegexAst, anchoredStart :: Boolean, anchoredEnd :: Boolean }
stripOuterAnchors ast =
  case ast of
    RSeq xs ->
      let
        n = Array.length xs
        hasStart = n > 0 && isAnchorStart (unsafePartial (Array.unsafeIndex xs 0))
        hasEnd = n > 0 && isAnchorEnd (unsafePartial (Array.unsafeIndex xs (n - 1)))
        lo = if hasStart then 1 else 0
        hi = if hasEnd then n - 1 else n
        body =
          if lo >= hi then REmpty
          else if hi - lo == 1 then unsafePartial (Array.unsafeIndex xs lo)
          else RSeq (Array.slice lo hi xs)
      in { ast: body, anchoredStart: hasStart, anchoredEnd: hasEnd }
    RAlt branches ->
      let
        stripped = map stripOuterAnchors branches
        allStart = Array.all (\s -> s.anchoredStart) stripped
        allEnd = Array.all (\s -> s.anchoredEnd) stripped
      in if allStart && allEnd then
           { ast: RAlt (map (\s -> s.ast) stripped), anchoredStart: true, anchoredEnd: true }
         else if allStart then
           { ast: RAlt (map (\s -> if s.anchoredEnd then RSeq [s.ast, RAnchorEnd] else s.ast) stripped)
           , anchoredStart: true
           , anchoredEnd: false
           }
         else
           { ast, anchoredStart: false, anchoredEnd: false }
    RAnchorStart -> { ast: REmpty, anchoredStart: true, anchoredEnd: false }
    RAnchorEnd -> { ast: REmpty, anchoredStart: false, anchoredEnd: true }
    _ -> { ast, anchoredStart: false, anchoredEnd: false }
  where
  isAnchorStart RAnchorStart = true
  isAnchorStart _ = false
  isAnchorEnd RAnchorEnd = true
  isAnchorEnd _ = false

hasInternalAssertions :: RegexAst -> Boolean
hasInternalAssertions REmpty = false
hasInternalAssertions (RMatch _) = false
hasInternalAssertions RAnchorStart = true
hasInternalAssertions RAnchorEnd = true
hasInternalAssertions RWordBound = true
hasInternalAssertions RNotWordBound = true
hasInternalAssertions (RSeq xs) = Array.any hasInternalAssertions xs
hasInternalAssertions (RAlt xs) = Array.any hasInternalAssertions xs
hasInternalAssertions (RRepeat sub _ _) = hasInternalAssertions sub

allMatchersDfaFriendly :: RegexAst -> Boolean
allMatchersDfaFriendly REmpty = true
allMatchersDfaFriendly (RMatch m) = isDfaFriendlyMatcher m
allMatchersDfaFriendly (RSeq xs) = Array.all allMatchersDfaFriendly xs
allMatchersDfaFriendly (RAlt xs) = Array.all allMatchersDfaFriendly xs
allMatchersDfaFriendly (RRepeat sub _ _) = allMatchersDfaFriendly sub
allMatchersDfaFriendly _ = true

minMatchLen :: RegexAst -> Int
minMatchLen REmpty = 0
minMatchLen (RMatch _) = 1
minMatchLen RAnchorStart = 0
minMatchLen RAnchorEnd = 0
minMatchLen RWordBound = 0
minMatchLen RNotWordBound = 0
minMatchLen (RSeq xs) = go 0 0
  where
  n = Array.length xs
  go i s
    | i >= n = s
    | otherwise = go (i + 1) (s + minMatchLen (unsafePartial (Array.unsafeIndex xs i)))
minMatchLen (RAlt xs) =
  let len = Array.length xs
  in if len == 0 then 0
     else go 1 (minMatchLen (unsafePartial (Array.unsafeIndex xs 0)))
  where
  n = Array.length xs
  go i cur
    | i >= n = cur
    | otherwise = go (i + 1) (min cur (minMatchLen (unsafePartial (Array.unsafeIndex xs i))))
minMatchLen (RRepeat sub lo _) = lo * minMatchLen sub

maxMatchLen :: RegexAst -> Int
maxMatchLen REmpty = 0
maxMatchLen (RMatch _) = 1
maxMatchLen RAnchorStart = 0
maxMatchLen RAnchorEnd = 0
maxMatchLen RWordBound = 0
maxMatchLen RNotWordBound = 0
maxMatchLen (RSeq xs) = go 0 0
  where
  n = Array.length xs
  go i acc
    | i >= n = acc
    | otherwise =
        let m = maxMatchLen (unsafePartial (Array.unsafeIndex xs i))
        in if m < 0 then -1 else go (i + 1) (acc + m)
maxMatchLen (RAlt xs) =
  let len = Array.length xs
  in if len == 0 then 0
     else go 0 0
  where
  n = Array.length xs
  go i cur
    | i >= n = cur
    | otherwise =
        let m = maxMatchLen (unsafePartial (Array.unsafeIndex xs i))
        in if m < 0 then -1 else go (i + 1) (max cur m)
maxMatchLen (RRepeat sub _ hi)
  | hi < 0 = -1
  | otherwise =
      let m = maxMatchLen sub
      in if m < 0 then -1 else hi * m

extractPureLiteral :: RegexAst -> Maybe (Tuple String Int)
extractPureLiteral REmpty = Just (Tuple "" 0)
extractPureLiteral (RMatch (CMChar c)) =
  Just (Tuple (CodePoints.singleton (codePointFromInt c)) 1)
extractPureLiteral (RSeq xs) = go 0 []
  where
  n = Array.length xs
  go i acc
    | i >= n = Just (Tuple (CodePoints.fromCodePointArray acc) (Array.length acc))
    | otherwise =
        case unsafePartial (Array.unsafeIndex xs i) of
          RMatch (CMChar c) -> go (i + 1) (Array.snoc acc (codePointFromInt c))
          REmpty -> go (i + 1) acc
          _ -> Nothing
extractPureLiteral _ = Nothing

codePointFromInt :: Int -> CodePoint
codePointFromInt n = fromMaybe (CodePoints.codePointFromChar '?') (toEnum n)

tryFixedAsciiSwar :: RegexAst -> Maybe CompiledRegex
tryFixedAsciiSwar rootAst = ST.run do
  losMut <- STArray.new
  hisMut <- STArray.new
  okRef <- STRef.new true
  let
    collect node = do
      ok <- STRef.read okRef
      if not ok then pure unit
      else case node of
        REmpty -> pure unit
        RMatch (CMChar c) ->
          if c >= 1 && c <= 127 then do
            cur <- STArray.length losMut
            if cur >= 64 then void (STRef.write false okRef)
            else do
              void (STArray.push c losMut)
              void (STArray.push c hisMut)
          else void (STRef.write false okRef)
        RMatch (CMClass false los his) ->
          if Array.length los == 1 then do
            let lo = unsafePartial (Array.unsafeIndex los 0)
            let hi = unsafePartial (Array.unsafeIndex his 0)
            if lo >= 1 && hi <= 127 then do
              cur <- STArray.length losMut
              if cur >= 64 then void (STRef.write false okRef)
              else do
                void (STArray.push lo losMut)
                void (STArray.push hi hisMut)
            else void (STRef.write false okRef)
          else void (STRef.write false okRef)
        RSeq xs -> do
          let n = Array.length xs
          ST.for 0 n \i ->
            collect (unsafePartial (Array.unsafeIndex xs i))
        RRepeat sub lo hi ->
          if lo == hi && lo >= 0 && lo <= 64 then
            ST.for 0 lo \_ -> collect sub
          else
            void (STRef.write false okRef)
        _ -> void (STRef.write false okRef)
  collect rootAst
  ok <- STRef.read okRef
  total <- STArray.length losMut
  if not ok || total <= 0 || total > 64 then pure Nothing
  else do
    los <- STArray.unsafeFreeze losMut
    his <- STArray.unsafeFreeze hisMut
    let nWords = (total + 3) `zshr` 2
    pairsMut <- STArray.new
    ST.for 0 nWords \wi -> do
      let b0 = wi * 4
      let lo0 = unsafePartial (Array.unsafeIndex los b0)
      let hi0 = unsafePartial (Array.unsafeIndex his b0)
      let lo1 = if b0 + 1 < total then unsafePartial (Array.unsafeIndex los (b0 + 1)) else 0
      let hi1 = if b0 + 1 < total then unsafePartial (Array.unsafeIndex his (b0 + 1)) else 0
      let lo2 = if b0 + 2 < total then unsafePartial (Array.unsafeIndex los (b0 + 2)) else 0
      let hi2 = if b0 + 2 < total then unsafePartial (Array.unsafeIndex his (b0 + 2)) else 0
      let lo3 = if b0 + 3 < total then unsafePartial (Array.unsafeIndex los (b0 + 3)) else 0
      let hi3 = if b0 + 3 < total then unsafePartial (Array.unsafeIndex his (b0 + 3)) else 0
      let loW = lo0 .|. (lo1 `shl` 8) .|. (lo2 `shl` 16) .|. (lo3 `shl` 24)
      let hiW = hi0 .|. (hi1 `shl` 8) .|. (hi2 `shl` 16) .|. (hi3 `shl` 24)
      let hiM = hiW .|. (-2139062144)
      void (STArray.push loW pairsMut)
      void (STArray.push hiM pairsMut)
    pairs <- STArray.unsafeFreeze pairsMut
    pure (Just (RFixedAsciiSwar pairs total))

tryPrefixSingleRangeSwar :: RegexAst -> Maybe CompiledRegex
tryPrefixSingleRangeSwar (RRepeat (RMatch (CMClass false los his)) lo hi) =
  if Array.length los == 1 then
    let
      tLo = unsafePartial (Array.unsafeIndex los 0)
      tHi = unsafePartial (Array.unsafeIndex his 0)
    in if tLo >= 1 && tHi <= 127 then
         let
           tailLoW = tLo .|. (tLo `shl` 8) .|. (tLo `shl` 16) .|. (tLo `shl` 24)
           tailHiM = (tHi .|. (tHi `shl` 8) .|. (tHi `shl` 16) .|. (tHi `shl` 24)) .|. (-2139062144)
         in Just (RPrefixSingleRangeSwar lo hi tailLoW tailHiM tailLoW tailHiM tLo tHi)
       else Nothing
  else Nothing
tryPrefixSingleRangeSwar (RSeq xs) =
  let n = Array.length xs
  in if n < 2 then Nothing
     else
       case unsafePartial (Array.unsafeIndex xs (n - 1)) of
         RRepeat (RMatch (CMClass false los his)) lo hi | Array.length los == 1 ->
           let
             tLo = unsafePartial (Array.unsafeIndex los 0)
             tHi = unsafePartial (Array.unsafeIndex his 0)
           in if tLo < 1 || tHi > 127 then Nothing
              else ST.run do
                pLosMut <- STArray.new
                pHisMut <- STArray.new
                okRef <- STRef.new true
                let
                  collectPfx node = do
                    ok <- STRef.read okRef
                    if not ok then pure unit
                    else case node of
                      REmpty -> pure unit
                      RMatch (CMChar c) ->
                        if c >= 1 && c <= 127 then do
                          cur <- STArray.length pLosMut
                          if cur >= 4 then void (STRef.write false okRef)
                          else do
                            void (STArray.push c pLosMut)
                            void (STArray.push c pHisMut)
                        else void (STRef.write false okRef)
                      RMatch (CMClass false pLos pHis) ->
                        if Array.length pLos == 1 then do
                          let a = unsafePartial (Array.unsafeIndex pLos 0)
                          let b = unsafePartial (Array.unsafeIndex pHis 0)
                          if a >= 1 && b <= 127 then do
                            cur <- STArray.length pLosMut
                            if cur >= 4 then void (STRef.write false okRef)
                            else do
                              void (STArray.push a pLosMut)
                              void (STArray.push b pHisMut)
                          else void (STRef.write false okRef)
                        else void (STRef.write false okRef)
                      RSeq ys -> do
                        let yn = Array.length ys
                        ST.for 0 yn \yi -> collectPfx (unsafePartial (Array.unsafeIndex ys yi))
                      RRepeat sub rLo rHi ->
                        if rLo == rHi && rLo >= 0 && rLo <= 4 then
                          ST.for 0 rLo \_ -> collectPfx sub
                        else void (STRef.write false okRef)
                      _ -> void (STRef.write false okRef)
                ST.for 0 (n - 1) \i -> collectPfx (unsafePartial (Array.unsafeIndex xs i))
                ok <- STRef.read okRef
                pLen <- STArray.length pLosMut
                if not ok || pLen > 4 then pure Nothing
                else do
                  pLos <- STArray.unsafeFreeze pLosMut
                  pHis <- STArray.unsafeFreeze pHisMut
                  let bLo0 = if 0 < pLen then unsafePartial (Array.unsafeIndex pLos 0) else tLo
                  let bHi0 = if 0 < pLen then unsafePartial (Array.unsafeIndex pHis 0) else tHi
                  let bLo1 = if 1 < pLen then unsafePartial (Array.unsafeIndex pLos 1) else tLo
                  let bHi1 = if 1 < pLen then unsafePartial (Array.unsafeIndex pHis 1) else tHi
                  let bLo2 = if 2 < pLen then unsafePartial (Array.unsafeIndex pLos 2) else tLo
                  let bHi2 = if 2 < pLen then unsafePartial (Array.unsafeIndex pHis 2) else tHi
                  let bLo3 = if 3 < pLen then unsafePartial (Array.unsafeIndex pLos 3) else tLo
                  let bHi3 = if 3 < pLen then unsafePartial (Array.unsafeIndex pHis 3) else tHi
                  let w0Lo = bLo0 .|. (bLo1 `shl` 8) .|. (bLo2 `shl` 16) .|. (bLo3 `shl` 24)
                  let w0HiM = (bHi0 .|. (bHi1 `shl` 8) .|. (bHi2 `shl` 16) .|. (bHi3 `shl` 24)) .|. (-2139062144)
                  let tailLoW = tLo .|. (tLo `shl` 8) .|. (tLo `shl` 16) .|. (tLo `shl` 24)
                  let tailHiM = (tHi .|. (tHi `shl` 8) .|. (tHi `shl` 16) .|. (tHi `shl` 24)) .|. (-2139062144)
                  let minT = pLen + lo
                  let maxT = if hi < 0 then -1 else pLen + hi
                  pure (Just (RPrefixSingleRangeSwar minT maxT w0Lo w0HiM tailLoW tailHiM tLo tHi))
         _ -> Nothing
tryPrefixSingleRangeSwar _ = Nothing

tryAllAsciiClass :: RegexAst -> Maybe CompiledRegex
tryAllAsciiClass (RRepeat (RMatch m) lo hi) =
  if isAsciiOnlyMatcher m then
    Just (RAllAsciiClass (buildAsciiTable m) lo hi)
  else Nothing
tryAllAsciiClass (RMatch m) =
  if isAsciiOnlyMatcher m then
    Just (RAllAsciiClass (buildAsciiTable m) 1 1)
  else Nothing
tryAllAsciiClass (RSeq xs) =
  let n = Array.length xs
  in if n < 2 then Nothing
     else
       case unsafePartial (Array.unsafeIndex xs (n - 1)) of
         RRepeat (RMatch tailM) lo hi | isAsciiOnlyMatcher tailM ->
           if n == 2 then
             case unsafePartial (Array.unsafeIndex xs 0) of
               RMatch (CMChar c) | c < 128 ->
                 let
                   pfx = CodePoints.singleton (codePointFromInt c)
                   minT = 1 + lo
                   maxT = if hi < 0 then -1 else 1 + hi
                 in Just (RPrefixAsciiClass pfx 1 [c] (buildAsciiTable tailM) minT maxT)
               RMatch leadM | isAsciiOnlyMatcher leadM ->
                 let
                   minT = 1 + lo
                   maxT = if hi < 0 then -1 else 1 + hi
                 in Just (RLeadAsciiClass (buildAsciiTable leadM) (buildAsciiTable tailM) minT maxT)
               _ -> Nothing
           else
             case extractAsciiPrefixBytes xs (n - 1) of
               Just (Tuple pfx pfxBytes) ->
                 let
                   pLen = Array.length pfxBytes
                   minT = pLen + lo
                   maxT = if hi < 0 then -1 else pLen + hi
                 in Just (RPrefixAsciiClass pfx pLen pfxBytes (buildAsciiTable tailM) minT maxT)
               Nothing -> Nothing
         _ -> Nothing
tryAllAsciiClass _ = Nothing

extractSingleRangeRun :: RegexAst -> Maybe { lo :: Int, hi :: Int, minR :: Int, maxR :: Int }
extractSingleRangeRun (RRepeat (RMatch (CMClass false los his)) minR maxR) =
  if Array.length los == 1 then
    let
      lo = unsafePartial (Array.unsafeIndex los 0)
      hi = unsafePartial (Array.unsafeIndex his 0)
    in if lo >= 1 && hi <= 127 && minR >= 0 then Just { lo, hi, minR, maxR } else Nothing
  else Nothing
extractSingleRangeRun (RMatch (CMClass false los his)) =
  if Array.length los == 1 then
    let
      lo = unsafePartial (Array.unsafeIndex los 0)
      hi = unsafePartial (Array.unsafeIndex his 0)
    in if lo >= 1 && hi <= 127 then Just { lo, hi, minR: 1, maxR: 1 } else Nothing
  else Nothing
extractSingleRangeRun _ = Nothing

extractAsciiClassRun :: RegexAst -> Maybe { matcher :: CharMatcher, minR :: Int, maxR :: Int }
extractAsciiClassRun (RRepeat (RMatch m) minR maxR) =
  if isAsciiOnlyMatcher m && minR >= 0 then Just { matcher: m, minR, maxR } else Nothing
extractAsciiClassRun (RMatch m) =
  if isAsciiOnlyMatcher m then Just { matcher: m, minR: 1, maxR: 1 } else Nothing
extractAsciiClassRun _ = Nothing

-- | Anchored `^C1{min1,max1} D C2{min2,max2}$` with single-range ASCII classes and `D not in C1`.
tryRunDelimRun :: RegexAst -> Maybe CompiledRegex
tryRunDelimRun (RSeq xs) | Array.length xs == 3 =
  case extractSingleRangeRun (unsafePartial (Array.unsafeIndex xs 0))
     , unsafePartial (Array.unsafeIndex xs 1)
     , extractSingleRangeRun (unsafePartial (Array.unsafeIndex xs 2)) of
    Just r1, RMatch (CMChar d), Just r2 | d >= 1 && d <= 127 && (d < r1.lo || d > r1.hi) ->
      let
        minT = r1.minR + 1 + r2.minR
        maxT = if r1.maxR < 0 || r2.maxR < 0 then -1 else r1.maxR + 1 + r2.maxR
      in Just (RRunDelimRun [minT, maxT, r1.lo, r1.hi, r1.minR, r1.maxR, d, r2.lo, r2.hi, r2.minR, r2.maxR])
    _, _, _ -> Nothing
tryRunDelimRun _ = Nothing

-- | Anchored `^C1{min1,max1} D1 C2{min2,max2} D2 C3{min3,max3}$` where `D1 not in C1` and `D2 not in C3`.
-- | Unique split: first `D1` from left, last `D2` from right, middle checked against `C2`!
tryDelimSplit :: RegexAst -> Maybe CompiledRegex
tryDelimSplit (RSeq xs) | Array.length xs == 5 =
  case extractAsciiClassRun (unsafePartial (Array.unsafeIndex xs 0))
     , unsafePartial (Array.unsafeIndex xs 1)
     , extractAsciiClassRun (unsafePartial (Array.unsafeIndex xs 2))
     , unsafePartial (Array.unsafeIndex xs 3)
     , extractAsciiClassRun (unsafePartial (Array.unsafeIndex xs 4)) of
    Just r1, RMatch (CMChar d1), Just r2, RMatch (CMChar d2), Just r3
      | d1 >= 1 && d1 <= 127 && d2 >= 1 && d2 <= 127
          && not (matchChar r1.matcher d1)
          && not (matchChar r3.matcher d2) ->
        let
          minT = r1.minR + 1 + r2.minR + 1 + r3.minR
          maxT =
            if r1.maxR < 0 || r2.maxR < 0 || r3.maxR < 0 then -1
            else r1.maxR + 1 + r2.maxR + 1 + r3.maxR
          tbl = ST.run do
            arr <- STArray.new
            ST.for 0 128 \c -> do
              let
                bits =
                  (if matchChar r1.matcher c then 1 else 0)
                    .|. (if matchChar r2.matcher c then 2 else 0)
                    .|. (if matchChar r3.matcher c then 4 else 0)
              void (STArray.push bits arr)
            STArray.unsafeFreeze arr
        in Just (RDelimSplit [minT, maxT, d1, r1.minR, r1.maxR, d2, r2.minR, r2.maxR, r3.minR, r3.maxR] tbl)
    _, _, _, _, _ -> Nothing
tryDelimSplit _ = Nothing

extractAsciiPrefixBytes :: Array RegexAst -> Int -> Maybe (Tuple String (Array Int))
extractAsciiPrefixBytes xs count = ST.run do
  bytesMut <- STArray.new
  cpsMut <- STArray.new
  okRef <- STRef.new true
  iRef <- STRef.new 0
  ST.while
    ( do
        ok <- STRef.read okRef
        i <- STRef.read iRef
        pure (ok && i < count)
    )
    ( do
        i <- STRef.read iRef
        case unsafePartial (Array.unsafeIndex xs i) of
          RMatch (CMChar c) | c < 128 -> do
            void (STArray.push c bytesMut)
            void (STArray.push (codePointFromInt c) cpsMut)
            void (STRef.write (i + 1) iRef)
          REmpty ->
            void (STRef.write (i + 1) iRef)
          _ ->
            void (STRef.write false okRef)
    )
  ok <- STRef.read okRef
  if not ok then pure Nothing
  else do
    bytes <- STArray.unsafeFreeze bytesMut
    if Array.length bytes == 0 then pure Nothing
    else do
      cps <- STArray.unsafeFreeze cpsMut
      pure (Just (Tuple (CodePoints.fromCodePointArray cps) bytes))

isAsciiOnlyMatcher :: CharMatcher -> Boolean
isAsciiOnlyMatcher (CMChar c) = c < 128
isAsciiOnlyMatcher (CMClass false _ his) =
  let n = Array.length his
  in n == 0 || unsafePartial (Array.unsafeIndex his (n - 1)) < 128
isAsciiOnlyMatcher _ = false

buildAsciiTable :: CharMatcher -> Array Int
buildAsciiTable m = ST.run do
  tbl <- STArray.new
  ST.for 0 128 \c ->
    void (STArray.push (if matchChar m c then 1 else 0) tbl)
  STArray.unsafeFreeze tbl

-- ============================================================================
-- Thompson NFA Compiler
-- ============================================================================

compileNfaInsts :: RegexAst -> Boolean -> { insts :: Array NfaInst, start :: Int, matchIdx :: Int }
compileNfaInsts ast prependAnyStar = ST.run do
  insts <- STArray.new
  void (STArray.push IMatch insts)
  bodyStart <- emitAst insts ast 0
  startIdx <-
    if prependAnyStar then do
      splitIdx <- STArray.length insts
      let anyIdx = splitIdx + 1
      void (STArray.push (ISplit bodyStart anyIdx) insts)
      void (STArray.push (IChar CMTrueAny splitIdx) insts)
      pure splitIdx
    else
      pure bodyStart
  frozen <- STArray.unsafeFreeze insts
  pure { insts: frozen, start: startIdx, matchIdx: 0 }

emitAst :: forall r. STArray r NfaInst -> RegexAst -> Int -> ST.ST r Int
emitAst insts ast next = case ast of
  REmpty -> pure next
  RMatch m -> pushInst insts (IChar m next)
  RAnchorStart -> pushInst insts (IAnchorStart next)
  RAnchorEnd -> pushInst insts (IAnchorEnd next)
  RWordBound -> pushInst insts (IWordBound next)
  RNotWordBound -> pushInst insts (INotWordBound next)
  RSeq xs -> do
    let n = Array.length xs
    curRef <- STRef.new next
    iRef <- STRef.new (n - 1)
    ST.while
      (map (\i -> i >= 0) (STRef.read iRef))
      ( do
          i <- STRef.read iRef
          cur <- STRef.read curRef
          s <- emitAst insts (unsafePartial (Array.unsafeIndex xs i)) cur
          void (STRef.write s curRef)
          void (STRef.write (i - 1) iRef)
      )
    STRef.read curRef
  RAlt xs -> do
    let n = Array.length xs
    if n == 0 then pure next
    else if n == 1 then emitAst insts (unsafePartial (Array.unsafeIndex xs 0)) next
    else do
      lastStart <- emitAst insts (unsafePartial (Array.unsafeIndex xs (n - 1))) next
      curRef <- STRef.new lastStart
      iRef <- STRef.new (n - 2)
      ST.while
        (map (\i -> i >= 0) (STRef.read iRef))
        ( do
            i <- STRef.read iRef
            cur <- STRef.read curRef
            s <- emitAst insts (unsafePartial (Array.unsafeIndex xs i)) next
            sp <- pushInst insts (ISplit s cur)
            void (STRef.write sp curRef)
            void (STRef.write (i - 1) iRef)
        )
      STRef.read curRef
  RRepeat sub lo hi ->
    if lo == 0 && hi == 0 then
      pure next
    else if lo == 0 && hi < 0 then do
      spIdx <- pushInst insts (IJmp next)
      subStart <- emitAst insts sub spIdx
      void (STArray.poke spIdx (ISplit subStart next) insts)
      pure spIdx
    else if lo == 1 && hi < 0 then do
      spIdx <- pushInst insts (IJmp next)
      subStart <- emitAst insts sub spIdx
      void (STArray.poke spIdx (ISplit subStart next) insts)
      pure subStart
    else if lo == 0 && hi == 1 then do
      subStart <- emitAst insts sub next
      pushInst insts (ISplit subStart next)
    else do
      let safeLo = min lo 128
      let safeHi = if hi < 0 then -1 else min hi 128
      tailStart <-
        if safeHi < 0 then do
          spIdx <- pushInst insts (IJmp next)
          subStart <- emitAst insts sub spIdx
          void (STArray.poke spIdx (ISplit subStart next) insts)
          pure spIdx
        else do
          let optCount = safeHi - safeLo
          curRef <- STRef.new next
          ST.for 0 optCount \_ -> do
            cur <- STRef.read curRef
            subStart <- emitAst insts sub cur
            sp <- pushInst insts (ISplit subStart next)
            void (STRef.write sp curRef)
          STRef.read curRef
      reqRef <- STRef.new tailStart
      ST.for 0 safeLo \_ -> do
        cur <- STRef.read reqRef
        s <- emitAst insts sub cur
        void (STRef.write s reqRef)
      STRef.read reqRef

pushInst :: forall r. STArray r NfaInst -> NfaInst -> ST.ST r Int
pushInst insts inst = do
  idx <- STArray.length insts
  void (STArray.push inst insts)
  pure idx

-- ============================================================================
-- Subset Construction: NFA -> Compact Equivalence-Classed DFA (max 256 states)
-- ============================================================================

tryBuildDfa
  :: Array NfaInst
  -> Int
  -> Int
  -> Boolean
  -> Int
  -> Int
  -> Maybe CompiledRegex
tryBuildDfa insts startNfa matchIdx anchoredEnd minL maxL = ST.run do
  matchersMut <- STArray.new
  let numInsts = Array.length insts
  ST.for 0 numInsts \i ->
    case unsafePartial (Array.unsafeIndex insts i) of
      IChar m _ -> void (STArray.push m matchersMut)
      _ -> pure unit
  matchers <- STArray.unsafeFreeze matchersMut
  let numMatchers = Array.length matchers

  classMapMut <- STArray.new
  sigsMut <- STArray.new
  repCpsMut <- STArray.new

  let
    classifyCp :: forall r. Int -> STArray r (Array Boolean) -> STArray r Int -> ST.ST r Int
    classifyCp cp sigs reps = do
      sig <- STArray.new
      ST.for 0 numMatchers \mi ->
        void (STArray.push (matchChar (unsafePartial (Array.unsafeIndex matchers mi)) cp) sig)
      sigF <- STArray.unsafeFreeze sig
      nSigs <- STArray.length sigs
      foundRef <- STRef.new (-1)
      iRef <- STRef.new 0
      ST.while
        ( do
            f <- STRef.read foundRef
            i <- STRef.read iRef
            pure (f < 0 && i < nSigs)
        )
        ( do
            i <- STRef.read iRef
            existing <- unsafePeekST sigs i
            if existing == sigF then
              void (STRef.write i foundRef)
            else
              void (STRef.write (i + 1) iRef)
        )
      found <- STRef.read foundRef
      if found >= 0 then pure found
      else do
        void (STArray.push sigF sigs)
        void (STArray.push cp reps)
        pure nSigs

  ST.for 0 128 \c -> do
    cls <- classifyCp c sigsMut repCpsMut
    void (STArray.push cls classMapMut)
  nonAsciiCls <- classifyCp 0x00E9 sigsMut repCpsMut
  lineSepCls <- classifyCp 0x2028 sigsMut repCpsMut
  nonAsciiSpaceCls <- classifyCp 0x00A0 sigsMut repCpsMut

  classMap <- STArray.unsafeFreeze classMapMut
  repCps <- STArray.unsafeFreeze repCpsMut
  let numClasses = Array.length repCps

  let startSet = nfaEpsClosure insts [startNfa]
  dfaSets <- STArray.new
  void (STArray.push startSet dfaSets)
  acceptMut <- STArray.new
  void (STArray.push (if arrayContainsInt startSet matchIdx then 1 else 0) acceptMut)
  transMut <- STArray.new

  curStateRef <- STRef.new 0
  abortedRef <- STRef.new false

  ST.while
    ( do
        ab <- STRef.read abortedRef
        cur <- STRef.read curStateRef
        total <- STArray.length dfaSets
        pure (not ab && cur < total)
    )
    ( do
        cur <- STRef.read curStateRef
        curSet <- unsafePeekST dfaSets cur
        ST.for 0 numClasses \cls -> do
          ab <- STRef.read abortedRef
          if ab then pure unit
          else do
            let rep = unsafePartial (Array.unsafeIndex repCps cls)
            let nextSet = nfaStepSet insts curSet rep
            if Array.length nextSet == 0 then
              void (STArray.push (-1) transMut)
            else do
              existingId <- findDfaState dfaSets nextSet
              if existingId >= 0 then
                void (STArray.push existingId transMut)
              else do
                total <- STArray.length dfaSets
                if total >= 256 then
                  void (STRef.write true abortedRef)
                else do
                  void (STArray.push nextSet dfaSets)
                  void (STArray.push (if arrayContainsInt nextSet matchIdx then 1 else 0) acceptMut)
                  void (STArray.push total transMut)
        void (STRef.write (cur + 1) curStateRef)
    )

  aborted <- STRef.read abortedRef
  if aborted then
    pure Nothing
  else do
    trans <- STArray.unsafeFreeze transMut
    accept <- STArray.unsafeFreeze acceptMut
    let nonAsciiMeta = [nonAsciiCls, lineSepCls, nonAsciiSpaceCls]
    pure $ Just (RDfa classMap trans accept numClasses (if anchoredEnd then 1 else 0) minL maxL nonAsciiMeta)

findDfaState :: forall r. STArray r (Array Int) -> Array Int -> ST.ST r Int
findDfaState sets target = do
  n <- STArray.length sets
  foundRef <- STRef.new (-1)
  iRef <- STRef.new 0
  ST.while
    ( do
        f <- STRef.read foundRef
        i <- STRef.read iRef
        pure (f < 0 && i < n)
    )
    ( do
        i <- STRef.read iRef
        s <- unsafePeekST sets i
        if intArrayEq s target then
          void (STRef.write i foundRef)
        else
          void (STRef.write (i + 1) iRef)
    )
  STRef.read foundRef

intArrayEq :: Array Int -> Array Int -> Boolean
intArrayEq a b =
  let lenA = Array.length a
  in if lenA /= Array.length b then false
     else go 0
  where
  la = Array.length a
  go i
    | i >= la = true
    | unsafePartial (Array.unsafeIndex a i) == unsafePartial (Array.unsafeIndex b i) = go (i + 1)
    | otherwise = false

arrayContainsInt :: Array Int -> Int -> Boolean
arrayContainsInt arr target = go 0
  where
  n = Array.length arr
  go i
    | i >= n = false
    | unsafePartial (Array.unsafeIndex arr i) == target = true
    | otherwise = go (i + 1)

nfaEpsClosure :: Array NfaInst -> Array Int -> Array Int
nfaEpsClosure insts seeds = ST.run do
  let nInsts = Array.length insts
  seen <- STArray.new
  ST.for 0 nInsts \_ -> void (STArray.push false seen)
  stack <- STArray.new
  out <- STArray.new
  let nSeeds = Array.length seeds
  ST.for 0 nSeeds \i -> do
    let s = unsafePartial (Array.unsafeIndex seeds i)
    already <- unsafePeekST seen s
    when (not already) do
      void (STArray.poke s true seen)
      void (STArray.push s stack)
  ST.while
    (map (\l -> l > 0) (STArray.length stack))
    ( do
        mTop <- STArray.pop stack
        case mTop of
          Nothing -> pure unit
          Just st ->
            case unsafePartial (Array.unsafeIndex insts st) of
              ISplit a b -> do
                pushSeen seen stack a
                pushSeen seen stack b
              IJmp a ->
                pushSeen seen stack a
              _ ->
                void (STArray.push st out)
    )
  frozen <- STArray.unsafeFreeze out
  pure (Array.sort frozen)
  where
  pushSeen :: forall r. STArray r Boolean -> STArray r Int -> Int -> ST.ST r Unit
  pushSeen seen stack idx = do
    already <- unsafePeekST seen idx
    when (not already) do
      void (STArray.poke idx true seen)
      void (STArray.push idx stack)

nfaStepSet :: Array NfaInst -> Array Int -> Int -> Array Int
nfaStepSet insts curSet cp =
  let
    nextSeeds = ST.run do
      out <- STArray.new
      let n = Array.length curSet
      ST.for 0 n \i -> do
        let st = unsafePartial (Array.unsafeIndex curSet i)
        case unsafePartial (Array.unsafeIndex insts st) of
          IChar m nxt ->
            when (matchChar m cp) (void (STArray.push nxt out))
          _ -> pure unit
      STArray.unsafeFreeze out
  in if Array.length nextSeeds == 0 then []
     else nfaEpsClosure insts nextSeeds

-- ============================================================================
-- Top-Level Regex Compilation
-- ============================================================================

compileRegex :: String -> Either String CompiledRegex
compileRegex pat =
  case parseRegexAst pat of
    Left err -> Left err
    Right rawAst ->
      let
        stripped = stripOuterAnchors rawAst
        body = stripped.ast
        ancS = stripped.anchoredStart
        ancE = stripped.anchoredEnd
        minL = minMatchLen body
        maxL = if ancS && ancE then maxMatchLen body else -1
      in case body of
           REmpty ->
             if ancS && ancE then Right (RExact "" 0)
             else Right RAlwaysTrue
           _ ->
             case extractPureLiteral body of
               Just (Tuple lit litLen) ->
                 if ancS && ancE then Right (RExact lit litLen)
                 else if ancS && isAllAsciiStr lit then Right (RPrefix lit litLen)
                 else if not ancS && not ancE then Right (RContains lit litLen)
                 else compileGeneral rawAst body ancS ancE minL maxL
               Nothing ->
                 if ancS && ancE then
                   case tryFixedAsciiSwar body of
                     Just swar -> Right swar
                     Nothing ->
                       case tryPrefixSingleRangeSwar body of
                         Just pSwar -> Right pSwar
                         Nothing ->
                           case tryRunDelimRun body of
                             Just rdr -> Right rdr
                             Nothing ->
                               case tryAllAsciiClass body of
                                 Just fast -> Right fast
                                 Nothing -> compileGeneral rawAst body ancS ancE minL maxL
                 else
                   compileGeneral rawAst body ancS ancE minL maxL

isAllAsciiStr :: String -> Boolean
isAllAsciiStr s =
  let
    cps = CodePoints.toCodePointArray s
    n = Array.length cps
    go i
      | i >= n = true
      | unsafeCpAt cps i >= 128 = false
      | otherwise = go (i + 1)
  in go 0

compileGeneral :: RegexAst -> RegexAst -> Boolean -> Boolean -> Int -> Int -> Either String CompiledRegex
compileGeneral rawAst body ancS ancE minL maxL =
  let
    canUseDfa = not (hasInternalAssertions body) && allMatchersDfaFriendly body
  in if canUseDfa then
       let nfa = compileNfaInsts body (not ancS)
       in case tryBuildDfa nfa.insts nfa.start nfa.matchIdx ancE minL maxL of
            Just dfa -> Right dfa
            Nothing ->
              let fullNfa = compileNfaInsts rawAst false
              in Right (RNfa fullNfa.insts fullNfa.start ancS minL maxL)
     else
       let fullNfa = compileNfaInsts rawAst false
       in Right (RNfa fullNfa.insts fullNfa.start ancS minL maxL)

-- ============================================================================
-- High-Speed Regex Execution (Zero-Allocation ASCII Buffer Slice Fast Path!)
-- ============================================================================

matchRegexStr :: CompiledRegex -> String -> Boolean
matchRegexStr rx s = matchRegex rx s (CodePoints.countPrefix (\_ -> true) s)

matchRegex :: CompiledRegex -> String -> Int -> Boolean
matchRegex rx s cpLen = matchRegexPacked rx s cpLen []

-- | Zero-allocation regex execution using 4-byte-packed ASCII Int32 words when available.
-- | Falls back transparently to Unicode CodePointArray for non-ASCII / manual strings.
matchRegexPacked :: CompiledRegex -> String -> Int -> Array Int -> Boolean
matchRegexPacked (RDfa classMap trans accept stride ancEnd minL maxL nonAsciiMeta) s cpLen packedWords =
  if cpLen < minL || (maxL >= 0 && cpLen > maxL) then false
  else if cpLen == 0 then
    unsafePartial (Array.unsafeIndex accept 0) == 1
  else if Array.length packedWords > 0 then
    if ancEnd == 1 then
      runDfaPackedAnchored classMap stride trans accept 0 packedWords cpLen
    else
      runDfaPackedUnanchored classMap stride trans accept 0 packedWords cpLen
  else
    let
      nonAsciiCls = unsafePartial (Array.unsafeIndex nonAsciiMeta 0)
      lineSepCls = unsafePartial (Array.unsafeIndex nonAsciiMeta 1)
      nonAsciiSpaceCls = unsafePartial (Array.unsafeIndex nonAsciiMeta 2)
      cps = CodePoints.toCodePointArray s
    in if ancEnd == 1 then
         runDfaAnchored classMap nonAsciiCls lineSepCls nonAsciiSpaceCls stride trans accept 0 cps (Array.length cps)
       else
         runDfaUnanchored classMap nonAsciiCls lineSepCls nonAsciiSpaceCls stride trans accept 0 cps (Array.length cps)
matchRegexPacked (RFixedAsciiSwar swarPairs fixedLen) s cpLen packedWords =
  if cpLen /= fixedLen then false
  else if Array.length packedWords > 0 then
    runFixedSwarWordsOff swarPairs packedWords 0 (Array.length swarPairs `zshr` 1) 0
  else
    runFixedSwarString swarPairs s fixedLen
matchRegexPacked (RPrefixSingleRangeSwar minT maxT w0Lo w0HiM tailLoW tailHiM tLo tHi) s cpLen packedWords =
  if cpLen < minT || (maxT >= 0 && cpLen > maxT) then false
  else if cpLen == 0 then true
  else if Array.length packedWords > 0 then
    runPrefixRangeSwarWordsOff w0Lo w0HiM tailLoW tailHiM tLo tHi packedWords 0 cpLen
  else
    runPrefixRangeSwarString w0Lo w0HiM tLo tHi s cpLen
matchRegexPacked (RRunDelimRun meta) s cpLen packedWords =
  let
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if cpLen < minT || (maxT >= 0 && cpLen > maxT) then false
     else if Array.length packedWords > 0 then
       runRunDelimRunWordsOff meta packedWords 0 cpLen
     else
       runRunDelimRunString meta s cpLen
matchRegexPacked (RDelimSplit meta tbl) s cpLen packedWords =
  let
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if cpLen < minT || (maxT >= 0 && cpLen > maxT) then false
     else if Array.length packedWords > 0 then
       runDelimSplitWordsOff meta tbl packedWords 0 cpLen
     else
       runDelimSplitString meta tbl s cpLen
matchRegexPacked (RAllAsciiClass tbl minL maxL) s cpLen packedWords =
  if cpLen < minL || (maxL >= 0 && cpLen > maxL) then false
  else if cpLen == 0 then true
  else if Array.length packedWords > 0 then
    runAsciiClassPacked tbl packedWords cpLen
  else
    CodeUnits.countPrefix
      ( \c ->
          let code = fromEnum c
          in if code < 128 then unsafePartial (Array.unsafeIndex tbl code) == 1 else false
      )
      s == cpLen
matchRegexPacked (RPrefixAsciiClass pfx pLen pBytes tbl minT maxT) s cpLen packedWords =
  if cpLen < minT || (maxT >= 0 && cpLen > maxT) then false
  else if Array.length packedWords > 0 then
    runPrefixAsciiClassPacked pBytes pLen tbl packedWords cpLen
  else if CodeUnits.take pLen s == pfx then
    CodeUnits.countPrefix
      ( \c ->
          let code = fromEnum c
          in if code < 128 then unsafePartial (Array.unsafeIndex tbl code) == 1 else false
      )
      (CodeUnits.drop pLen s) == (cpLen - pLen)
  else false
matchRegexPacked (RLeadAsciiClass leadTbl tailTbl minT maxT) s cpLen packedWords =
  if cpLen < minT || (maxT >= 0 && cpLen > maxT) then false
  else if Array.length packedWords > 0 then
    runLeadAsciiClassPacked leadTbl tailTbl packedWords cpLen
  else
    case CodeUnits.charAt 0 s of
      Just c0 ->
        let code0 = fromEnum c0
        in if code0 < 128 && unsafePartial (Array.unsafeIndex leadTbl code0) == 1 then
             CodeUnits.countPrefix
               ( \c ->
                   let code = fromEnum c
                   in if code < 128 then unsafePartial (Array.unsafeIndex tailTbl code) == 1 else false
               )
               (CodeUnits.drop 1 s) == (cpLen - 1)
           else false
      Nothing -> false
matchRegexPacked (RExact lit litLen) s cpLen _ =
  cpLen == litLen && s == lit
matchRegexPacked (RPrefix lit litLen) s cpLen _ =
  cpLen >= litLen && CodeUnits.take litLen s == lit
matchRegexPacked (RContains lit litLen) s cpLen _ =
  cpLen >= litLen && CodeUnits.contains (Pattern lit) s
matchRegexPacked (RNfa insts start ancS minL maxL) s cpLen _ =
  if cpLen < minL || (maxL >= 0 && cpLen > maxL) then false
  else runNfa insts start ancS (CodePoints.toCodePointArray s)
matchRegexPacked RAlwaysTrue _ _ _ = true
matchRegexPacked RAlwaysFalse _ _ _ = false

-- | Zero-allocation regex matching for JObject keys (avoids countCodePoints & CodePointArray
-- | for all ASCII class, prefix-class, lead-class, and literal regex plans!).
matchRegexKey :: CompiledRegex -> String -> Boolean
matchRegexKey (RFixedAsciiSwar swarPairs fixedLen) s =
  runFixedSwarString swarPairs s fixedLen
matchRegexKey (RPrefixSingleRangeSwar minT maxT w0Lo w0HiM _ _ tLo tHi) s =
  let len = CodeUnits.length s
  in if len < minT || (maxT >= 0 && len > maxT) then false
     else if len == 0 then true
     else runPrefixRangeSwarString w0Lo w0HiM tLo tHi s len
matchRegexKey (RRunDelimRun meta) s =
  let
    len = CodeUnits.length s
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if len < minT || (maxT >= 0 && len > maxT) then false
     else runRunDelimRunString meta s len
matchRegexKey (RDelimSplit meta tbl) s =
  let
    len = CodeUnits.length s
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if len < minT || (maxT >= 0 && len > maxT) then false
     else runDelimSplitString meta tbl s len
matchRegexKey (RAllAsciiClass tbl minL maxL) s =
  let cuLen = CodeUnits.length s
  in if cuLen < minL || (maxL >= 0 && cuLen > maxL) then false
     else if cuLen == 0 then true
     else
       CodeUnits.countPrefix
         ( \c ->
             let code = fromEnum c
             in if code < 128 then unsafePartial (Array.unsafeIndex tbl code) == 1 else false
         )
         s == cuLen
matchRegexKey (RPrefixAsciiClass pfx pLen _ tbl minT maxT) s =
  case CodeUnits.stripPrefix (Pattern pfx) s of
    Nothing -> false
    Just rest ->
      let
        rLen = CodeUnits.length rest
        totLen = pLen + rLen
      in if totLen < minT || (maxT >= 0 && totLen > maxT) then false
         else
           CodeUnits.countPrefix
             ( \c ->
                 let code = fromEnum c
                 in if code < 128 then unsafePartial (Array.unsafeIndex tbl code) == 1 else false
             )
             rest == rLen
matchRegexKey (RLeadAsciiClass leadTbl tailTbl minT maxT) s =
  case CodeUnits.uncons s of
    Nothing -> false
    Just { head, tail } ->
      let code0 = fromEnum head
      in if code0 < 128 && unsafePartial (Array.unsafeIndex leadTbl code0) == 1 then
           let
             tLen = CodeUnits.length tail
             totLen = 1 + tLen
           in if totLen < minT || (maxT >= 0 && totLen > maxT) then false
              else
                CodeUnits.countPrefix
                  ( \c ->
                      let code = fromEnum c
                      in if code < 128 then unsafePartial (Array.unsafeIndex tailTbl code) == 1 else false
                  )
                  tail == tLen
         else false
matchRegexKey (RExact lit _) s = s == lit
matchRegexKey (RPrefix lit _) s = CodeUnits.take (CodeUnits.length lit) s == lit
matchRegexKey (RContains lit _) s = CodeUnits.contains (Pattern lit) s
matchRegexKey RAlwaysTrue _ = true
matchRegexKey RAlwaysFalse _ = false
matchRegexKey rx s = matchRegexStr rx s

-- | Zero-allocation regex matching directly on a flat `bytes :: Array Int` slice
-- | starting at word index `baseOff` with `pwLen` words and exact ASCII length `cpLen`.
-- | Returns: 1 (match), 0 (no match), -1 (fallback to String matcher needed).
matchRegexBytes :: CompiledRegex -> Int -> Array Int -> Int -> Int -> Int
matchRegexBytes (RDfa classMap trans accept stride ancEnd minL maxL _) cpLen words baseOff pwLen =
  if cpLen < minL || (maxL >= 0 && cpLen > maxL) then 0
  else if cpLen == 0 then
    if unsafePartial (Array.unsafeIndex accept 0) == 1 then 1 else 0
  else if pwLen > 0 then
    let
      ok =
        if ancEnd == 1 then
          runDfaPackedAnchoredOff classMap stride trans accept words baseOff cpLen
        else
          runDfaPackedUnanchoredOff classMap stride trans accept words baseOff cpLen
    in if ok then 1 else 0
  else -1
matchRegexBytes (RFixedAsciiSwar swarPairs fixedLen) cpLen words baseOff pwLen =
  if cpLen /= fixedLen then 0
  else if pwLen > 0 then
    if runFixedSwarWordsOff swarPairs words baseOff (Array.length swarPairs `zshr` 1) 0 then 1 else 0
  else -1
matchRegexBytes (RPrefixSingleRangeSwar minT maxT w0Lo w0HiM tailLoW tailHiM tLo tHi) cpLen words baseOff pwLen =
  if cpLen < minT || (maxT >= 0 && cpLen > maxT) then 0
  else if cpLen == 0 then 1
  else if pwLen > 0 then
    if runPrefixRangeSwarWordsOff w0Lo w0HiM tailLoW tailHiM tLo tHi words baseOff cpLen then 1 else 0
  else -1
matchRegexBytes (RRunDelimRun meta) cpLen words baseOff pwLen =
  let
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if cpLen < minT || (maxT >= 0 && cpLen > maxT) then 0
     else if pwLen > 0 then
       if runRunDelimRunWordsOff meta words baseOff cpLen then 1 else 0
     else -1
matchRegexBytes (RDelimSplit meta tbl) cpLen words baseOff pwLen =
  let
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if cpLen < minT || (maxT >= 0 && cpLen > maxT) then 0
     else if pwLen > 0 then
       if runDelimSplitWordsOff meta tbl words baseOff cpLen then 1 else 0
     else -1
matchRegexBytes (RAllAsciiClass tbl minL maxL) cpLen words baseOff pwLen =
  if cpLen < minL || (maxL >= 0 && cpLen > maxL) then 0
  else if cpLen == 0 then 1
  else if pwLen > 0 then
    if runAsciiClassPackedOff tbl words baseOff cpLen then 1 else 0
  else -1
matchRegexBytes (RPrefixAsciiClass _ pLen pBytes tbl minT maxT) cpLen words baseOff pwLen =
  if cpLen < minT || (maxT >= 0 && cpLen > maxT) then 0
  else if pwLen > 0 then
    if runPrefixAsciiClassPackedOff pBytes pLen tbl words baseOff cpLen then 1 else 0
  else -1
matchRegexBytes (RLeadAsciiClass leadTbl tailTbl minT maxT) cpLen words baseOff pwLen =
  if cpLen < minT || (maxT >= 0 && cpLen > maxT) then 0
  else if pwLen > 0 then
    if runLeadAsciiClassPackedOff leadTbl tailTbl words baseOff cpLen then 1 else 0
  else -1
matchRegexBytes RAlwaysTrue _ _ _ _ = 1
matchRegexBytes RAlwaysFalse _ _ _ _ = 0
matchRegexBytes _ _ _ _ _ = -1

-- | Zero-allocation regex matching on a byte range `[byteStart, byteStart + keyLen)`
-- | inside null-delimited packed ASCII key words starting at `words[wordsBase]`.
-- | Returns: 1 (match), 0 (no match), -1 (fallback to matchRegexKey needed).
matchRegexPackedKey :: CompiledRegex -> Array Int -> Int -> Int -> Int -> Int
matchRegexPackedKey (RFixedAsciiSwar swarPairs fixedLen) words wordsBase byteStart keyLen =
  if keyLen /= fixedLen then 0
  else if runFixedSwarKey swarPairs words wordsBase byteStart fixedLen 0 then 1 else 0
matchRegexPackedKey (RPrefixSingleRangeSwar minT maxT w0Lo w0HiM _ _ tLo tHi) words wordsBase byteStart keyLen =
  if keyLen < minT || (maxT >= 0 && keyLen > maxT) then 0
  else if keyLen == 0 then 1
  else if runPrefixRangeSwarKey w0Lo w0HiM tLo tHi words wordsBase byteStart keyLen 0 then 1 else 0
matchRegexPackedKey (RRunDelimRun meta) words wordsBase byteStart keyLen =
  let
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if keyLen < minT || (maxT >= 0 && keyLen > maxT) then 0
     else if runRunDelimRunKey meta words wordsBase byteStart keyLen then 1 else 0
matchRegexPackedKey (RDelimSplit meta tbl) words wordsBase byteStart keyLen =
  let
    minT = unsafePartial (Array.unsafeIndex meta 0)
    maxT = unsafePartial (Array.unsafeIndex meta 1)
  in if keyLen < minT || (maxT >= 0 && keyLen > maxT) then 0
     else if runDelimSplitKey meta tbl words wordsBase byteStart keyLen then 1 else 0
matchRegexPackedKey (RAllAsciiClass tbl minL maxL) words wordsBase byteStart keyLen =
  if keyLen < minL || (maxL >= 0 && keyLen > maxL) then 0
  else if keyLen == 0 then 1
  else if runKeyAsciiClass tbl words wordsBase byteStart keyLen 0 then 1 else 0
matchRegexPackedKey (RPrefixAsciiClass _ pLen pBytes tbl minT maxT) words wordsBase byteStart keyLen =
  if keyLen < minT || (maxT >= 0 && keyLen > maxT) then 0
  else if runKeyPrefixBytes pBytes pLen words wordsBase byteStart 0
       && runKeyAsciiClass tbl words wordsBase (byteStart + pLen) (keyLen - pLen) 0 then 1
  else 0
matchRegexPackedKey (RLeadAsciiClass leadTbl tailTbl minT maxT) words wordsBase byteStart keyLen =
  if keyLen < minT || (maxT >= 0 && keyLen > maxT) then 0
  else
    let
      w0 = unsafePartial (Array.unsafeIndex words (wordsBase + (byteStart `zshr` 2)))
      b0 = (w0 `zshr` ((byteStart .&. 3) * 8)) .&. 0x7F
    in if unsafePartial (Array.unsafeIndex leadTbl b0) == 1
            && runKeyAsciiClass tailTbl words wordsBase (byteStart + 1) (keyLen - 1) 0 then 1
       else 0
matchRegexPackedKey (RDfa classMap trans accept stride ancEnd minL maxL _) words wordsBase byteStart keyLen =
  if keyLen < minL || (maxL >= 0 && keyLen > maxL) then 0
  else if keyLen == 0 then
    if unsafePartial (Array.unsafeIndex accept 0) == 1 then 1 else 0
  else
    let
      ok =
        if ancEnd == 1 then
          runKeyDfaAnchored classMap stride trans accept words wordsBase byteStart keyLen
        else
          runKeyDfaUnanchored classMap stride trans accept words wordsBase byteStart keyLen
    in if ok then 1 else 0
matchRegexPackedKey RAlwaysTrue _ _ _ _ = 1
matchRegexPackedKey RAlwaysFalse _ _ _ _ = 0
matchRegexPackedKey _ _ _ _ _ = -1

runFixedSwarWordsOff :: Array Int -> Array Int -> Int -> Int -> Int -> Boolean
runFixedSwarWordsOff swarPairs words baseOff nWords i
  | i >= nWords = true
  | otherwise =
      let
        w = unsafePartial (Array.unsafeIndex words (baseOff + i))
        loW = unsafePartial (Array.unsafeIndex swarPairs (i * 2))
        hiM = unsafePartial (Array.unsafeIndex swarPairs (i * 2 + 1))
        m = -2139062144
      in if ((((w .|. m) - loW) .&. (hiM - w)) .&. m) == m then
           runFixedSwarWordsOff swarPairs words baseOff nWords (i + 1)
         else false

runFixedSwarString :: Array Int -> String -> Int -> Boolean
runFixedSwarString swarPairs s fixedLen =
  if CodeUnits.length s /= fixedLen then false
  else go 0
  where
  go i
    | i >= fixedLen = true
    | otherwise =
        case CodeUnits.charAt i s of
          Nothing -> false
          Just ch ->
            let
              c = fromEnum ch
              wi = i `zshr` 2
              sh = (i .&. 3) * 8
              lo = (unsafePartial (Array.unsafeIndex swarPairs (wi * 2)) `zshr` sh) .&. 0x7F
              hi = (unsafePartial (Array.unsafeIndex swarPairs (wi * 2 + 1)) `zshr` sh) .&. 0x7F
            in if c >= lo && c <= hi then go (i + 1) else false

runFixedSwarKey :: Array Int -> Array Int -> Int -> Int -> Int -> Int -> Boolean
runFixedSwarKey swarPairs words wordsBase byteStart fixedLen i
  | i >= fixedLen = true
  | otherwise =
      let
        bi = byteStart + i
        w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
        b = (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
        wi = i `zshr` 2
        sh = (i .&. 3) * 8
        lo = (unsafePartial (Array.unsafeIndex swarPairs (wi * 2)) `zshr` sh) .&. 0x7F
        hi = (unsafePartial (Array.unsafeIndex swarPairs (wi * 2 + 1)) `zshr` sh) .&. 0x7F
      in if b >= lo && b <= hi then runFixedSwarKey swarPairs words wordsBase byteStart fixedLen (i + 1)
         else false

runPrefixRangeSwarWordsOff :: Int -> Int -> Int -> Int -> Int -> Int -> Array Int -> Int -> Int -> Boolean
runPrefixRangeSwarWordsOff w0Lo w0HiM tailLoW tailHiM tLo tHi words baseOff totalLen =
  let
    m = -2139062144
    w0 = unsafePartial (Array.unsafeIndex words baseOff)
  in if totalLen >= 4 then
       if ((((w0 .|. m) - w0Lo) .&. (w0HiM - w0)) .&. m) == m then
         goTail (baseOff + 1) (totalLen - 4)
       else false
     else
       let
         b0 = w0 .&. 0x7F
         lo0 = w0Lo .&. 0x7F
         hi0 = w0HiM .&. 0x7F
       in if b0 < lo0 || b0 > hi0 then false
          else if totalLen == 1 then true
          else
            let
              b1 = (w0 `zshr` 8) .&. 0x7F
              lo1 = (w0Lo `zshr` 8) .&. 0x7F
              hi1 = (w0HiM `zshr` 8) .&. 0x7F
            in if b1 < lo1 || b1 > hi1 then false
               else if totalLen == 2 then true
               else
                 let
                   b2 = (w0 `zshr` 16) .&. 0x7F
                   lo2 = (w0Lo `zshr` 16) .&. 0x7F
                   hi2 = (w0HiM `zshr` 16) .&. 0x7F
                 in b2 >= lo2 && b2 <= hi2
  where
  goTail wi rem
    | rem >= 4 =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          m = -2139062144
        in if ((((w .|. m) - tailLoW) .&. (tailHiM - w)) .&. m) == m then
             goTail (wi + 1) (rem - 4)
           else false
    | rem == 0 = true
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          b0 = w .&. 0x7F
        in if b0 < tLo || b0 > tHi then false
           else if rem == 1 then true
           else
             let b1 = (w `zshr` 8) .&. 0x7F
             in if b1 < tLo || b1 > tHi then false
                else if rem == 2 then true
                else
                  let b2 = (w `zshr` 16) .&. 0x7F
                  in b2 >= tLo && b2 <= tHi

runPrefixRangeSwarString :: Int -> Int -> Int -> Int -> String -> Int -> Boolean
runPrefixRangeSwarString w0Lo w0HiM tLo tHi s cpLen =
  if CodeUnits.length s /= cpLen then false
  else go 0
  where
  go i
    | i >= cpLen = true
    | otherwise =
        case CodeUnits.charAt i s of
          Nothing -> false
          Just ch ->
            let
              c = fromEnum ch
              lo = if i < 4 then (w0Lo `zshr` (i * 8)) .&. 0x7F else tLo
              hi = if i < 4 then (w0HiM `zshr` (i * 8)) .&. 0x7F else tHi
            in if c >= lo && c <= hi then go (i + 1) else false

runPrefixRangeSwarKey :: Int -> Int -> Int -> Int -> Array Int -> Int -> Int -> Int -> Int -> Boolean
runPrefixRangeSwarKey w0Lo w0HiM tLo tHi words wordsBase byteStart keyLen i
  | i >= keyLen = true
  | otherwise =
      let
        bi = byteStart + i
        w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
        b = (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
        lo = if i < 4 then (w0Lo `zshr` (i * 8)) .&. 0x7F else tLo
        hi = if i < 4 then (w0HiM `zshr` (i * 8)) .&. 0x7F else tHi
      in if b >= lo && b <= hi then
           runPrefixRangeSwarKey w0Lo w0HiM tLo tHi words wordsBase byteStart keyLen (i + 1)
         else false

runRunDelimRunWordsOff :: Array Int -> Array Int -> Int -> Int -> Boolean
runRunDelimRunWordsOff meta words baseOff totalLen =
  let
    lo1 = unsafePartial (Array.unsafeIndex meta 2)
    hi1 = unsafePartial (Array.unsafeIndex meta 3)
    min1 = unsafePartial (Array.unsafeIndex meta 4)
    max1 = unsafePartial (Array.unsafeIndex meta 5)
    d = unsafePartial (Array.unsafeIndex meta 6)
    lo2 = unsafePartial (Array.unsafeIndex meta 7)
    hi2 = unsafePartial (Array.unsafeIndex meta 8)
    min2 = unsafePartial (Array.unsafeIndex meta 9)
    max2 = unsafePartial (Array.unsafeIndex meta 10)
    byteAt i =
      let w = unsafePartial (Array.unsafeIndex words (baseOff + (i `zshr` 2)))
      in (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
    scan1 i
      | i >= totalLen = false
      | otherwise =
          let b = byteAt i
          in if b == d then
               let len2 = totalLen - 1 - i
               in if i >= min1 && (max1 < 0 || i <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                    scan2 (i + 1)
                  else false
             else if b >= lo1 && b <= hi1 then scan1 (i + 1)
             else false
    scan2 i
      | i >= totalLen = true
      | otherwise =
          let b = byteAt i
          in if b >= lo2 && b <= hi2 then scan2 (i + 1) else false
  in scan1 0

runRunDelimRunString :: Array Int -> String -> Int -> Boolean
runRunDelimRunString meta s len =
  if CodeUnits.length s /= len then false
  else
    let
      lo1 = unsafePartial (Array.unsafeIndex meta 2)
      hi1 = unsafePartial (Array.unsafeIndex meta 3)
      min1 = unsafePartial (Array.unsafeIndex meta 4)
      max1 = unsafePartial (Array.unsafeIndex meta 5)
      d = unsafePartial (Array.unsafeIndex meta 6)
      lo2 = unsafePartial (Array.unsafeIndex meta 7)
      hi2 = unsafePartial (Array.unsafeIndex meta 8)
      min2 = unsafePartial (Array.unsafeIndex meta 9)
      max2 = unsafePartial (Array.unsafeIndex meta 10)
      scan1 i
        | i >= len = false
        | otherwise =
            case CodeUnits.charAt i s of
              Nothing -> false
              Just ch ->
                let b = fromEnum ch
                in if b == d then
                     let len2 = len - 1 - i
                     in if i >= min1 && (max1 < 0 || i <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                          scan2 (i + 1)
                        else false
                   else if b >= lo1 && b <= hi1 then scan1 (i + 1)
                   else false
      scan2 i
        | i >= len = true
        | otherwise =
            case CodeUnits.charAt i s of
              Nothing -> false
              Just ch ->
                let b = fromEnum ch
                in if b >= lo2 && b <= hi2 then scan2 (i + 1) else false
    in scan1 0

runRunDelimRunKey :: Array Int -> Array Int -> Int -> Int -> Int -> Boolean
runRunDelimRunKey meta words wordsBase byteStart keyLen =
  let
    lo1 = unsafePartial (Array.unsafeIndex meta 2)
    hi1 = unsafePartial (Array.unsafeIndex meta 3)
    min1 = unsafePartial (Array.unsafeIndex meta 4)
    max1 = unsafePartial (Array.unsafeIndex meta 5)
    d = unsafePartial (Array.unsafeIndex meta 6)
    lo2 = unsafePartial (Array.unsafeIndex meta 7)
    hi2 = unsafePartial (Array.unsafeIndex meta 8)
    min2 = unsafePartial (Array.unsafeIndex meta 9)
    max2 = unsafePartial (Array.unsafeIndex meta 10)
    byteAt i =
      let
        bi = byteStart + i
        w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
      in (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
    scan1 i
      | i >= keyLen = false
      | otherwise =
          let b = byteAt i
          in if b == d then
               let len2 = keyLen - 1 - i
               in if i >= min1 && (max1 < 0 || i <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                    scan2 (i + 1)
                  else false
             else if b >= lo1 && b <= hi1 then scan1 (i + 1)
             else false
    scan2 i
      | i >= keyLen = true
      | otherwise =
          let b = byteAt i
          in if b >= lo2 && b <= hi2 then scan2 (i + 1) else false
  in scan1 0

runDelimSplitWordsOff :: Array Int -> Array Int -> Array Int -> Int -> Int -> Boolean
runDelimSplitWordsOff meta tbl words baseOff totalLen =
  let
    d1 = unsafePartial (Array.unsafeIndex meta 2)
    min1 = unsafePartial (Array.unsafeIndex meta 3)
    max1 = unsafePartial (Array.unsafeIndex meta 4)
    d2 = unsafePartial (Array.unsafeIndex meta 5)
    min2 = unsafePartial (Array.unsafeIndex meta 6)
    max2 = unsafePartial (Array.unsafeIndex meta 7)
    min3 = unsafePartial (Array.unsafeIndex meta 8)
    max3 = unsafePartial (Array.unsafeIndex meta 9)
    byteAt i =
      let w = unsafePartial (Array.unsafeIndex words (baseOff + (i `zshr` 2)))
      in (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
    scan1 i
      | i >= totalLen = false
      | otherwise =
          let b = byteAt i
          in if b == d1 then
               if i >= min1 && (max1 < 0 || i <= max1) then scan3 i (totalLen - 1)
               else false
             else if (unsafePartial (Array.unsafeIndex tbl b) .&. 1) /= 0 then scan1 (i + 1)
             else false
    scan3 p1 j
      | j <= p1 = false
      | otherwise =
          let b = byteAt j
          in if b == d2 then
               let
                 len3 = totalLen - 1 - j
                 len2 = j - p1 - 1
               in if len3 >= min3 && (max3 < 0 || len3 <= max3) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                    scan2 (p1 + 1) j
                  else false
             else if (unsafePartial (Array.unsafeIndex tbl b) .&. 4) /= 0 then scan3 p1 (j - 1)
             else false
    scan2 k p2
      | k >= p2 = true
      | otherwise =
          let b = byteAt k
          in if (unsafePartial (Array.unsafeIndex tbl b) .&. 2) /= 0 then scan2 (k + 1) p2
             else false
  in scan1 0

runDelimSplitString :: Array Int -> Array Int -> String -> Int -> Boolean
runDelimSplitString meta tbl s len =
  if CodeUnits.length s /= len then false
  else
    let
      d1 = unsafePartial (Array.unsafeIndex meta 2)
      min1 = unsafePartial (Array.unsafeIndex meta 3)
      max1 = unsafePartial (Array.unsafeIndex meta 4)
      d2 = unsafePartial (Array.unsafeIndex meta 5)
      min2 = unsafePartial (Array.unsafeIndex meta 6)
      max2 = unsafePartial (Array.unsafeIndex meta 7)
      min3 = unsafePartial (Array.unsafeIndex meta 8)
      max3 = unsafePartial (Array.unsafeIndex meta 9)
      scan1 i
        | i >= len = false
        | otherwise =
            case CodeUnits.charAt i s of
              Nothing -> false
              Just ch ->
                let b = fromEnum ch
                in if b == d1 then
                     if i >= min1 && (max1 < 0 || i <= max1) then scan3 i (len - 1)
                     else false
                   else if b < 128 && (unsafePartial (Array.unsafeIndex tbl b) .&. 1) /= 0 then scan1 (i + 1)
                   else false
      scan3 p1 j
        | j <= p1 = false
        | otherwise =
            case CodeUnits.charAt j s of
              Nothing -> false
              Just ch ->
                let b = fromEnum ch
                in if b == d2 then
                     let
                       len3 = len - 1 - j
                       len2 = j - p1 - 1
                     in if len3 >= min3 && (max3 < 0 || len3 <= max3) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                          scan2 (p1 + 1) j
                        else false
                   else if b < 128 && (unsafePartial (Array.unsafeIndex tbl b) .&. 4) /= 0 then scan3 p1 (j - 1)
                   else false
      scan2 k p2
        | k >= p2 = true
        | otherwise =
            case CodeUnits.charAt k s of
              Nothing -> false
              Just ch ->
                let b = fromEnum ch
                in if b < 128 && (unsafePartial (Array.unsafeIndex tbl b) .&. 2) /= 0 then scan2 (k + 1) p2
                   else false
    in scan1 0

runDelimSplitKey :: Array Int -> Array Int -> Array Int -> Int -> Int -> Int -> Boolean
runDelimSplitKey meta tbl words wordsBase byteStart keyLen =
  let
    d1 = unsafePartial (Array.unsafeIndex meta 2)
    min1 = unsafePartial (Array.unsafeIndex meta 3)
    max1 = unsafePartial (Array.unsafeIndex meta 4)
    d2 = unsafePartial (Array.unsafeIndex meta 5)
    min2 = unsafePartial (Array.unsafeIndex meta 6)
    max2 = unsafePartial (Array.unsafeIndex meta 7)
    min3 = unsafePartial (Array.unsafeIndex meta 8)
    max3 = unsafePartial (Array.unsafeIndex meta 9)
    byteAt i =
      let
        bi = byteStart + i
        w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
      in (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
    scan1 i
      | i >= keyLen = false
      | otherwise =
          let b = byteAt i
          in if b == d1 then
               if i >= min1 && (max1 < 0 || i <= max1) then scan3 i (keyLen - 1)
               else false
             else if (unsafePartial (Array.unsafeIndex tbl b) .&. 1) /= 0 then scan1 (i + 1)
             else false
    scan3 p1 j
      | j <= p1 = false
      | otherwise =
          let b = byteAt j
          in if b == d2 then
               let
                 len3 = keyLen - 1 - j
                 len2 = j - p1 - 1
               in if len3 >= min3 && (max3 < 0 || len3 <= max3) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                    scan2 (p1 + 1) j
                  else false
             else if (unsafePartial (Array.unsafeIndex tbl b) .&. 4) /= 0 then scan3 p1 (j - 1)
             else false
    scan2 k p2
      | k >= p2 = true
      | otherwise =
          let b = byteAt k
          in if (unsafePartial (Array.unsafeIndex tbl b) .&. 2) /= 0 then scan2 (k + 1) p2
             else false
  in scan1 0

runKeyPrefixBytes :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Boolean
runKeyPrefixBytes pBytes pLen words wordsBase byteStart i
  | i >= pLen = true
  | otherwise =
      let
        bi = byteStart + i
        w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
        b = (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
      in if b == unsafePartial (Array.unsafeIndex pBytes i) then
           runKeyPrefixBytes pBytes pLen words wordsBase byteStart (i + 1)
         else false

runKeyAsciiClass :: Array Int -> Array Int -> Int -> Int -> Int -> Int -> Boolean
runKeyAsciiClass tbl words wordsBase byteStart len i
  | i >= len = true
  | otherwise =
      let
        bi = byteStart + i
        w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
        b = (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
      in if unsafePartial (Array.unsafeIndex tbl b) == 1 then
           runKeyAsciiClass tbl words wordsBase byteStart len (i + 1)
         else false

runKeyDfaAnchored :: Array Int -> Int -> Array Int -> Array Int -> Array Int -> Int -> Int -> Int -> Boolean
runKeyDfaAnchored classMap stride trans accept words wordsBase byteStart keyLen = go 0 0
  where
  go i st
    | i >= keyLen = unsafePartial (Array.unsafeIndex accept st) == 1
    | otherwise =
        let
          bi = byteStart + i
          w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
          b = (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
          nxt = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap b)))
        in if nxt < 0 then false else go (i + 1) nxt

runKeyDfaUnanchored :: Array Int -> Int -> Array Int -> Array Int -> Array Int -> Int -> Int -> Int -> Boolean
runKeyDfaUnanchored classMap stride trans accept words wordsBase byteStart keyLen = go 0 0
  where
  go i st
    | unsafePartial (Array.unsafeIndex accept st) == 1 = true
    | i >= keyLen = false
    | otherwise =
        let
          bi = byteStart + i
          w = unsafePartial (Array.unsafeIndex words (wordsBase + (bi `zshr` 2)))
          b = (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
          nxt = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap b)))
        in if nxt < 0 then false else go (i + 1) nxt

runAsciiClassPackedOff :: Array Int -> Array Int -> Int -> Int -> Boolean
runAsciiClassPackedOff tbl words baseOff totalLen = go baseOff totalLen
  where
  go wi rem
    | rem >= 4 =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tbl (w .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 8) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 16) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl (w `zshr` 24)) == 1 then
             go (wi + 1) (rem - 4)
           else false
    | rem == 0 = true
    | otherwise =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tbl (w .&. 0x7F)) /= 1 then false
           else if rem >= 2 && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 8) .&. 0x7F)) /= 1 then false
           else if rem >= 3 && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 16) .&. 0x7F)) /= 1 then false
           else true

runPrefixAsciiClassPackedOff :: Array Int -> Int -> Array Int -> Array Int -> Int -> Int -> Boolean
runPrefixAsciiClassPackedOff pBytes pLen tbl words baseOff totalLen =
  if checkPrefix 0 then checkTail pLen
  else false
  where
  checkPrefix i
    | i >= pLen = true
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words (baseOff + (i `zshr` 2)))
          b = (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
        in if b == unsafePartial (Array.unsafeIndex pBytes i) then checkPrefix (i + 1)
           else false
  checkTail i
    | i >= totalLen = true
    | (i .&. 3) == 0 && (totalLen - i) >= 4 =
        let w = unsafePartial (Array.unsafeIndex words (baseOff + (i `zshr` 2)))
        in if unsafePartial (Array.unsafeIndex tbl (w .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 8) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 16) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl (w `zshr` 24)) == 1 then
             checkTail (i + 4)
           else false
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words (baseOff + (i `zshr` 2)))
          b = (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
        in if unsafePartial (Array.unsafeIndex tbl b) == 1 then checkTail (i + 1)
           else false

runLeadAsciiClassPackedOff :: Array Int -> Array Int -> Array Int -> Int -> Int -> Boolean
runLeadAsciiClassPackedOff leadTbl tailTbl words baseOff totalLen =
  let w0 = unsafePartial (Array.unsafeIndex words baseOff)
  in if unsafePartial (Array.unsafeIndex leadTbl (w0 .&. 0x7F)) /= 1 then false
     else if totalLen == 1 then true
     else if unsafePartial (Array.unsafeIndex tailTbl ((w0 `zshr` 8) .&. 0x7F)) /= 1 then false
     else if totalLen == 2 then true
     else if unsafePartial (Array.unsafeIndex tailTbl ((w0 `zshr` 16) .&. 0x7F)) /= 1 then false
     else if totalLen == 3 then true
     else if unsafePartial (Array.unsafeIndex tailTbl (w0 `zshr` 24)) /= 1 then false
     else if totalLen == 4 then true
     else goWords (baseOff + 1) (totalLen - 4)
  where
  goWords wi rem
    | rem >= 4 =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tailTbl (w .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 8) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 16) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tailTbl (w `zshr` 24)) == 1 then
             goWords (wi + 1) (rem - 4)
           else false
    | rem == 0 = true
    | otherwise =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tailTbl (w .&. 0x7F)) /= 1 then false
           else if rem >= 2 && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 8) .&. 0x7F)) /= 1 then false
           else if rem >= 3 && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 16) .&. 0x7F)) /= 1 then false
           else true

runDfaPackedAnchoredOff
  :: Array Int -> Int -> Array Int -> Array Int -> Array Int -> Int -> Int -> Boolean
runDfaPackedAnchoredOff classMap stride trans accept words baseOff totalLen = go baseOff totalLen 0
  where
  go wi rem st
    | rem >= 4 =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          s1 = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap (w .&. 0x7F))))
        in if s1 < 0 then false
           else
             let s2 = unsafePartial (Array.unsafeIndex trans (s1 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 8) .&. 0x7F))))
             in if s2 < 0 then false
                else
                  let s3 = unsafePartial (Array.unsafeIndex trans (s2 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 16) .&. 0x7F))))
                  in if s3 < 0 then false
                     else
                       let s4 = unsafePartial (Array.unsafeIndex trans (s3 * stride + unsafePartial (Array.unsafeIndex classMap (w `zshr` 24))))
                       in if s4 < 0 then false
                          else go (wi + 1) (rem - 4) s4
    | rem == 0 = unsafePartial (Array.unsafeIndex accept st) == 1
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          s1 = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap (w .&. 0x7F))))
        in if s1 < 0 then false
           else if rem == 1 then unsafePartial (Array.unsafeIndex accept s1) == 1
           else
             let s2 = unsafePartial (Array.unsafeIndex trans (s1 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 8) .&. 0x7F))))
             in if s2 < 0 then false
                else if rem == 2 then unsafePartial (Array.unsafeIndex accept s2) == 1
                else
                  let s3 = unsafePartial (Array.unsafeIndex trans (s2 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 16) .&. 0x7F))))
                  in if s3 < 0 then false
                     else unsafePartial (Array.unsafeIndex accept s3) == 1

runDfaPackedUnanchoredOff
  :: Array Int -> Int -> Array Int -> Array Int -> Array Int -> Int -> Int -> Boolean
runDfaPackedUnanchoredOff classMap stride trans accept words baseOff totalLen = go 0 baseOff 0
  where
  go byteIdx wi st
    | unsafePartial (Array.unsafeIndex accept st) == 1 = true
    | byteIdx >= totalLen = false
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          shift = (byteIdx .&. 3) * 8
          b = (w `zshr` shift) .&. 0x7F
          next = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap b)))
        in if next < 0 then false
           else
             let nextBi = byteIdx + 1
             in go nextBi (if (nextBi .&. 3) == 0 then wi + 1 else wi) next

-- | Zero-allocation prefix + ASCII class check on packed Int32 words.
runPrefixAsciiClassPacked :: Array Int -> Int -> Array Int -> Array Int -> Int -> Boolean
runPrefixAsciiClassPacked pBytes pLen tbl words totalLen =
  if checkPrefix 0 then checkTail pLen
  else false
  where
  checkPrefix i
    | i >= pLen = true
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words (i `zshr` 2))
          b = (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
        in if b == unsafePartial (Array.unsafeIndex pBytes i) then checkPrefix (i + 1)
           else false
  checkTail i
    | i >= totalLen = true
    | (i .&. 3) == 0 && (totalLen - i) >= 4 =
        let w = unsafePartial (Array.unsafeIndex words (i `zshr` 2))
        in if unsafePartial (Array.unsafeIndex tbl (w .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 8) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 16) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl (w `zshr` 24)) == 1 then
             checkTail (i + 4)
           else false
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words (i `zshr` 2))
          b = (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
        in if unsafePartial (Array.unsafeIndex tbl b) == 1 then checkTail (i + 1)
           else false

-- | Zero-allocation lead-class + tail-class check on packed Int32 words.
runLeadAsciiClassPacked :: Array Int -> Array Int -> Array Int -> Int -> Boolean
runLeadAsciiClassPacked leadTbl tailTbl words totalLen =
  let w0 = unsafePartial (Array.unsafeIndex words 0)
  in if unsafePartial (Array.unsafeIndex leadTbl (w0 .&. 0x7F)) /= 1 then false
     else if totalLen == 1 then true
     else if unsafePartial (Array.unsafeIndex tailTbl ((w0 `zshr` 8) .&. 0x7F)) /= 1 then false
     else if totalLen == 2 then true
     else if unsafePartial (Array.unsafeIndex tailTbl ((w0 `zshr` 16) .&. 0x7F)) /= 1 then false
     else if totalLen == 3 then true
     else if unsafePartial (Array.unsafeIndex tailTbl (w0 `zshr` 24)) /= 1 then false
     else if totalLen == 4 then true
     else goWords 1 (totalLen - 4)
  where
  goWords wi rem
    | rem >= 4 =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tailTbl (w .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 8) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 16) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tailTbl (w `zshr` 24)) == 1 then
             goWords (wi + 1) (rem - 4)
           else false
    | rem == 0 = true
    | otherwise =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tailTbl (w .&. 0x7F)) /= 1 then false
           else if rem >= 2 && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 8) .&. 0x7F)) /= 1 then false
           else if rem >= 3 && unsafePartial (Array.unsafeIndex tailTbl ((w `zshr` 16) .&. 0x7F)) /= 1 then false
           else true

-- | 4x unrolled zero-allocation ASCII character-class check on packed Int32 words.
runAsciiClassPacked :: Array Int -> Array Int -> Int -> Boolean
runAsciiClassPacked tbl words totalLen = go 0 totalLen
  where
  go wi rem
    | rem >= 4 =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tbl (w .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 8) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 16) .&. 0x7F)) == 1
                && unsafePartial (Array.unsafeIndex tbl (w `zshr` 24)) == 1 then
             go (wi + 1) (rem - 4)
           else false
    | rem == 0 = true
    | otherwise =
        let w = unsafePartial (Array.unsafeIndex words wi)
        in if unsafePartial (Array.unsafeIndex tbl (w .&. 0x7F)) /= 1 then false
           else if rem >= 2 && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 8) .&. 0x7F)) /= 1 then false
           else if rem >= 3 && unsafePartial (Array.unsafeIndex tbl ((w `zshr` 16) .&. 0x7F)) /= 1 then false
           else true

-- | 4x unrolled zero-allocation anchored DFA loop on packed Int32 words!
runDfaPackedAnchored
  :: Array Int -> Int -> Array Int -> Array Int -> Int -> Array Int -> Int -> Boolean
runDfaPackedAnchored classMap stride trans accept startSt words totalLen = go 0 totalLen startSt
  where
  go wi rem st
    | rem >= 4 =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          s1 = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap (w .&. 0x7F))))
        in if s1 < 0 then false
           else
             let s2 = unsafePartial (Array.unsafeIndex trans (s1 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 8) .&. 0x7F))))
             in if s2 < 0 then false
                else
                  let s3 = unsafePartial (Array.unsafeIndex trans (s2 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 16) .&. 0x7F))))
                  in if s3 < 0 then false
                     else
                       let s4 = unsafePartial (Array.unsafeIndex trans (s3 * stride + unsafePartial (Array.unsafeIndex classMap (w `zshr` 24))))
                       in if s4 < 0 then false
                          else go (wi + 1) (rem - 4) s4
    | rem == 0 = unsafePartial (Array.unsafeIndex accept st) == 1
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          s1 = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap (w .&. 0x7F))))
        in if s1 < 0 then false
           else if rem == 1 then unsafePartial (Array.unsafeIndex accept s1) == 1
           else
             let s2 = unsafePartial (Array.unsafeIndex trans (s1 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 8) .&. 0x7F))))
             in if s2 < 0 then false
                else if rem == 2 then unsafePartial (Array.unsafeIndex accept s2) == 1
                else
                  let s3 = unsafePartial (Array.unsafeIndex trans (s2 * stride + unsafePartial (Array.unsafeIndex classMap ((w `zshr` 16) .&. 0x7F))))
                  in if s3 < 0 then false
                     else unsafePartial (Array.unsafeIndex accept s3) == 1

-- | Zero-allocation unanchored DFA loop on packed Int32 words.
runDfaPackedUnanchored
  :: Array Int -> Int -> Array Int -> Array Int -> Int -> Array Int -> Int -> Boolean
runDfaPackedUnanchored classMap stride trans accept startSt words totalLen = go 0 0 startSt
  where
  go byteIdx wi st
    | unsafePartial (Array.unsafeIndex accept st) == 1 = true
    | byteIdx >= totalLen = false
    | otherwise =
        let
          w = unsafePartial (Array.unsafeIndex words wi)
          shift = (byteIdx .&. 3) * 8
          b = (w `zshr` shift) .&. 0x7F
          next = unsafePartial (Array.unsafeIndex trans (st * stride + unsafePartial (Array.unsafeIndex classMap b)))
        in if next < 0 then false
           else
             let nextBi = byteIdx + 1
             in go nextBi (if (nextBi .&. 3) == 0 then wi + 1 else wi) next

classifyNonAscii :: Int -> Int -> Int -> Int -> Int
classifyNonAscii cp nonAsciiCls lineSepCls nonAsciiSpaceCls =
  if cp == 0x2028 || cp == 0x2029 then lineSepCls
  else if isSpaceCp cp then nonAsciiSpaceCls
  else nonAsciiCls

-- | Tight anchored-end DFA loop (zero accept check inside the character loop!).
runDfaAnchored
  :: Array Int -> Int -> Int -> Int -> Int -> Array Int -> Array Int -> Int -> Array CodePoint -> Int -> Boolean
runDfaAnchored classMap nonAsciiCls lineSepCls nonAsciiSpaceCls stride trans accept startSt cps len =
  go 0 startSt
  where
  go i st
    | i >= len = unsafePartial (Array.unsafeIndex accept st) == 1
    | otherwise =
        let
          cp = fromEnum (unsafePartial (Array.unsafeIndex cps i))
          cls =
            if cp < 128 then unsafePartial (Array.unsafeIndex classMap cp)
            else classifyNonAscii cp nonAsciiCls lineSepCls nonAsciiSpaceCls
          next = unsafePartial (Array.unsafeIndex trans (st * stride + cls))
        in if next < 0 then false
           else go (i + 1) next

-- | Unanchored-end DFA loop (early return true as soon as accept[st] == 1).
runDfaUnanchored
  :: Array Int -> Int -> Int -> Int -> Int -> Array Int -> Array Int -> Int -> Array CodePoint -> Int -> Boolean
runDfaUnanchored classMap nonAsciiCls lineSepCls nonAsciiSpaceCls stride trans accept startSt cps len =
  go 0 startSt
  where
  go i st
    | unsafePartial (Array.unsafeIndex accept st) == 1 = true
    | i >= len = false
    | otherwise =
        let
          cp = fromEnum (unsafePartial (Array.unsafeIndex cps i))
          cls =
            if cp < 128 then unsafePartial (Array.unsafeIndex classMap cp)
            else classifyNonAscii cp nonAsciiCls lineSepCls nonAsciiSpaceCls
          next = unsafePartial (Array.unsafeIndex trans (st * stride + cls))
        in if next < 0 then false
           else go (i + 1) next

runNfa :: Array NfaInst -> Int -> Boolean -> Array CodePoint -> Boolean
runNfa insts start anchoredStart cps = ST.run do
  let nInsts = Array.length insts
  let len = Array.length cps
  visited <- STArray.new
  ST.for 0 nInsts \_ -> void (STArray.push (-1) visited)
  curList <- STArray.new
  nextList <- STArray.new
  genRef <- STRef.new 0
  matchedRef <- STRef.new false

  let
    addState :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Boolean
    addState list vis gen pos st = do
      lastGen <- unsafePeekST vis st
      if lastGen == gen then pure false
      else do
        void (STArray.poke st gen vis)
        case unsafePartial (Array.unsafeIndex insts st) of
          IMatch -> pure true
          IJmp a -> addState list vis gen pos a
          ISplit a b -> do
            m1 <- addState list vis gen pos a
            if m1 then pure true
            else addState list vis gen pos b
          IAnchorStart a ->
            if pos == 0 then addState list vis gen pos a
            else pure false
          IAnchorEnd a ->
            if pos == len then addState list vis gen pos a
            else pure false
          IWordBound a ->
            if isWordBoundary cps len pos then addState list vis gen pos a
            else pure false
          INotWordBound a ->
            if not (isWordBoundary cps len pos) then addState list vis gen pos a
            else pure false
          IChar _ _ -> do
            void (STArray.push st list)
            pure false

  gen0 <- STRef.read genRef
  m0 <- addState curList visited gen0 0 start
  when m0 (void (STRef.write true matchedRef))

  posRef <- STRef.new 0
  ST.while
    ( do
        m <- STRef.read matchedRef
        p <- STRef.read posRef
        curLen <- STArray.length curList
        pure (not m && p < len && (curLen > 0 || not anchoredStart))
    )
    ( do
        p <- STRef.read posRef
        let cp = fromEnum (unsafePartial (Array.unsafeIndex cps p))
        gen <- STRef.modify (\g -> g + 1) genRef
        void (STArray.splice 0 1000000 [] nextList)
        curLen <- STArray.length curList
        ST.for 0 curLen \i -> do
          m <- STRef.read matchedRef
          if m then pure unit
          else do
            st <- unsafePeekST curList i
            case unsafePartial (Array.unsafeIndex insts st) of
              IChar matcher nxt ->
                when (matchChar matcher cp) do
                  hit <- addState nextList visited gen (p + 1) nxt
                  when hit (void (STRef.write true matchedRef))
              _ -> pure unit
        mNow <- STRef.read matchedRef
        when (not mNow && not anchoredStart) do
          hit <- addState nextList visited gen (p + 1) start
          when hit (void (STRef.write true matchedRef))
        void (STArray.splice 0 1000000 [] curList)
        nLen <- STArray.length nextList
        ST.for 0 nLen \i -> do
          s <- unsafePeekST nextList i
          void (STArray.push s curList)
        void (STRef.write (p + 1) posRef)
    )
  STRef.read matchedRef

-- | Exact code-point length bounds `(minLen, maxLen)` for any compiled regex (`-1` = unbounded).
regexLenBounds :: CompiledRegex -> Tuple Int Int
regexLenBounds RAlwaysTrue = Tuple 0 (-1)
regexLenBounds RAlwaysFalse = Tuple 1 0
regexLenBounds (RFixedAsciiSwar _ fixedLen) = Tuple fixedLen fixedLen
regexLenBounds (RPrefixSingleRangeSwar lo hi _ _ _ _ _ _) = Tuple lo hi
regexLenBounds (RRunDelimRun meta) = Tuple (unsafePartial (Array.unsafeIndex meta 0)) (unsafePartial (Array.unsafeIndex meta 1))
regexLenBounds (RDelimSplit meta _) = Tuple (unsafePartial (Array.unsafeIndex meta 0)) (unsafePartial (Array.unsafeIndex meta 1))
regexLenBounds (RAllAsciiClass _ lo hi) = Tuple lo hi
regexLenBounds (RPrefixAsciiClass _ _ _ _ lo hi) = Tuple lo hi
regexLenBounds (RLeadAsciiClass _ _ lo hi) = Tuple lo hi
regexLenBounds (RDfa _ _ _ _ _ lo hi _) = Tuple lo hi
regexLenBounds (RExact _ l) = Tuple l l
regexLenBounds (RPrefix _ l) = Tuple l (-1)
regexLenBounds (RContains _ l) = Tuple l (-1)
regexLenBounds (RNfa _ _ _ lo hi) = Tuple lo hi

-- | Serialize ASCII-fast compiled regex plans into a flat Int32 array for
-- | zero-clone, zero-pool-lookup execution directly from `CompiledSchema.ops`.
-- | Pre-relocates DFA transitions relative to `baseOff` with inline accept flags
-- | so DFA execution needs ZERO multiply, ZERO `trBase` add, and ZERO division!
packRegexToInts :: CompiledRegex -> Array Int
packRegexToInts = packRegexToIntsWithBase 0

packRegexToIntsWithBase :: Int -> CompiledRegex -> Array Int
packRegexToIntsWithBase _ RAlwaysTrue = [0]
packRegexToIntsWithBase _ RAlwaysFalse = [1]
packRegexToIntsWithBase _ (RAllAsciiClass tbl minL maxL) = ST.run do
  out <- STArray.new
  void (STArray.push 2 out)
  void (STArray.push minL out)
  void (STArray.push maxL out)
  ST.for 0 128 \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex tbl i)) out)
  STArray.unsafeFreeze out
packRegexToIntsWithBase _ (RPrefixAsciiClass _ pLen pBytes tbl minT maxT) = ST.run do
  out <- STArray.new
  void (STArray.push 3 out)
  void (STArray.push minT out)
  void (STArray.push maxT out)
  void (STArray.push pLen out)
  ST.for 0 pLen \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex pBytes i)) out)
  ST.for 0 128 \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex tbl i)) out)
  STArray.unsafeFreeze out
packRegexToIntsWithBase _ (RLeadAsciiClass leadTbl tailTbl minT maxT) = ST.run do
  out <- STArray.new
  void (STArray.push 4 out)
  void (STArray.push minT out)
  void (STArray.push maxT out)
  ST.for 0 128 \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex leadTbl i)) out)
  ST.for 0 128 \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex tailTbl i)) out)
  STArray.unsafeFreeze out
packRegexToIntsWithBase baseOff (RDfa classMap trans accept stride ancEnd minL maxL _) = ST.run do
  let nStates = Array.length accept
  let rowStride = stride + 1
  let trBase = baseOff + 131
  out <- STArray.new
  void (STArray.push (if ancEnd == 1 then 5 else 6) out)
  void (STArray.push minL out)
  void (STArray.push maxL out)
  ST.for 0 128 \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex classMap i) + 1) out)
  ST.for 0 nStates \s -> do
    void (STArray.push (unsafePartial (Array.unsafeIndex accept s)) out)
    let srcRow = s * stride
    ST.for 0 stride \c -> do
      let nxt = unsafePartial (Array.unsafeIndex trans (srcRow + c))
      void (STArray.push (if nxt < 0 then -1 else trBase + nxt * rowStride) out)
  STArray.unsafeFreeze out
packRegexToIntsWithBase _ (RFixedAsciiSwar swarPairs fixedLen) = ST.run do
  let nPairs = Array.length swarPairs
  let nWords = nPairs `zshr` 1
  out <- STArray.new
  void (STArray.push 7 out)
  void (STArray.push fixedLen out)
  void (STArray.push fixedLen out)
  void (STArray.push nWords out)
  ST.for 0 nPairs \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex swarPairs i)) out)
  STArray.unsafeFreeze out
packRegexToIntsWithBase _ (RPrefixSingleRangeSwar minT maxT w0Lo w0HiM tailLoW tailHiM tLo tHi) =
  [8, minT, maxT, w0Lo, w0HiM, tailLoW, tailHiM, tLo, tHi]
packRegexToIntsWithBase _ (RRunDelimRun meta) =
  let
    lo2 = unsafePartial (Array.unsafeIndex meta 7)
    hi2 = unsafePartial (Array.unsafeIndex meta 8)
    lo2W = lo2 .|. (lo2 `shl` 8) .|. (lo2 `shl` 16) .|. (lo2 `shl` 24)
    hi2M = (hi2 .|. (hi2 `shl` 8) .|. (hi2 `shl` 16) .|. (hi2 `shl` 24)) .|. (-2139062144)
  in
    [ 9
    , unsafePartial (Array.unsafeIndex meta 0)
    , unsafePartial (Array.unsafeIndex meta 1)
    , unsafePartial (Array.unsafeIndex meta 2)
    , unsafePartial (Array.unsafeIndex meta 3)
    , unsafePartial (Array.unsafeIndex meta 4)
    , unsafePartial (Array.unsafeIndex meta 5)
    , unsafePartial (Array.unsafeIndex meta 6)
    , lo2
    , hi2
    , unsafePartial (Array.unsafeIndex meta 9)
    , unsafePartial (Array.unsafeIndex meta 10)
    , lo2W
    , hi2M
    ]
packRegexToIntsWithBase _ (RDelimSplit meta tbl) = ST.run do
  out <- STArray.new
  void (STArray.push 10 out)
  ST.for 0 10 \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex meta i)) out)
  ST.for 0 128 \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex tbl i)) out)
  STArray.unsafeFreeze out
packRegexToIntsWithBase _ _ = []

isWordBoundary :: Array CodePoint -> Int -> Int -> Boolean
isWordBoundary cps len pos =
  let
    prevW = if pos > 0 then isWordCp (fromEnum (unsafePartial (Array.unsafeIndex cps (pos - 1)))) else false
    nextW = if pos < len then isWordCp (fromEnum (unsafePartial (Array.unsafeIndex cps pos))) else false
  in prevW /= nextW
