module Symfony.Routing.Regex
  ( QuantKind(..)
  , UnicodeProp(..)
  , PosixClass(..)
  , CharClassItem(..)
  , AnchorKind(..)
  , LookKind(..)
  , CaseFlag(..)
  , RegexNode(..)
  , Bitset128
  , FastMatcher(..)
  , CompiledMatcher
  , compileMatcher
  , compileMatcherNoLookaround
  , stripLookarounds
  , matchFull
  , matchAt
  , matchPossessiveSingle
  , fastMatcherKindName
  , parseRegex
  , isWordCodePoint
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int.Bits ((.&.), (.|.), shl)
import Data.Maybe (Maybe(..))
import Symfony.Routing.Encoding (stringToCodePoints, stringToUtf8Bytes)
import Symfony.Routing.UnicodeTables (isUnicodeL, isUnicodeLl, isUnicodeLu, isUnicodeM, isUnicodeN, isUnicodeP, isUnicodeS, isUnicodeZ)

data QuantKind
  = Greedy
  | Lazy
  | Possessive

derive instance eqQuantKind :: Eq QuantKind

data UnicodeProp
  = PropLetter
  | PropUpperLetter
  | PropLowerLetter
  | PropMark
  | PropNumber
  | PropPunct
  | PropSymbol
  | PropSeparator

derive instance eqUnicodeProp :: Eq UnicodeProp

data PosixClass
  = PosixAlnum
  | PosixAlpha
  | PosixAscii
  | PosixBlank
  | PosixCntrl
  | PosixDigit
  | PosixGraph
  | PosixLower
  | PosixPrint
  | PosixPunct
  | PosixSpace
  | PosixUpper
  | PosixWord
  | PosixXdigit

derive instance eqPosixClass :: Eq PosixClass

data CharClassItem
  = CcChar Int
  | CcRange Int Int
  | CcDigit Boolean
  | CcWord Boolean
  | CcSpace Boolean
  | CcPosix PosixClass Boolean
  | CcUnicodeProp UnicodeProp Boolean

derive instance eqCharClassItem :: Eq CharClassItem

data AnchorKind
  = AnchorStart
  | AnchorEnd
  | AnchorWordBound
  | AnchorNotWordBound

derive instance eqAnchorKind :: Eq AnchorKind

data LookKind
  = PosLookahead
  | NegLookahead
  | PosLookbehind
  | NegLookbehind

derive instance eqLookKind :: Eq LookKind

data CaseFlag
  = KeepCase
  | ForceInsensitive
  | ForceSensitive

derive instance eqCaseFlag :: Eq CaseFlag

data RegexNode
  = REmpty
  | RChar Int
  | RAny
  | RClass Boolean (Array CharClassItem)
  | RSeq (Array RegexNode)
  | RAlt (Array RegexNode)
  | RRepeat RegexNode Int (Maybe Int) QuantKind
  | RAnchor AnchorKind
  | RLook LookKind RegexNode
  | RGroup CaseFlag RegexNode

derive instance eqRegexNode :: Eq RegexNode

-- | 128-bit ASCII bitset split into five 26-bit chunks (bits 0..25 each,
-- | never setting bit 31) for 100% identical bitwise arithmetic across
-- | 32-bit JS Int and 64-bit Go/Rust/PHP/Python Int.
type Bitset128 =
  { b0 :: Int -- 0..25
  , b1 :: Int -- 26..51
  , b2 :: Int -- 52..77
  , b3 :: Int -- 78..103
  , b4 :: Int -- 104..127
  }

emptyBitset :: Bitset128
emptyBitset = { b0: 0, b1: 0, b2: 0, b3: 0, b4: 0 }

setBit128 :: Int -> Bitset128 -> Bitset128
setBit128 c bs
  | c < 0 || c >= 128 = bs
  | c < 26 = bs { b0 = bs.b0 .|. (1 `shl` c) }
  | c < 52 = bs { b1 = bs.b1 .|. (1 `shl` (c - 26)) }
  | c < 78 = bs { b2 = bs.b2 .|. (1 `shl` (c - 52)) }
  | c < 104 = bs { b3 = bs.b3 .|. (1 `shl` (c - 78)) }
  | otherwise = bs { b4 = bs.b4 .|. (1 `shl` (c - 104)) }

testBit128 :: Bitset128 -> Int -> Boolean
testBit128 bs c
  | c < 0 || c >= 128 = false
  | c < 26 = (bs.b0 .&. (1 `shl` c)) /= 0
  | c < 52 = (bs.b1 .&. (1 `shl` (c - 26))) /= 0
  | c < 78 = (bs.b2 .&. (1 `shl` (c - 52))) /= 0
  | c < 104 = (bs.b3 .&. (1 `shl` (c - 78))) /= 0
  | otherwise = (bs.b4 .&. (1 `shl` (c - 104))) /= 0

invertBitset :: Bitset128 -> Bitset128
invertBitset bs =
  let
    m26 = (1 `shl` 26) - 1
    m24 = (1 `shl` 24) - 1
  in
    { b0: m26 - bs.b0
    , b1: m26 - bs.b1
    , b2: m26 - bs.b2
    , b3: m26 - bs.b3
    , b4: m24 - bs.b4
    }

data FastMatcher
  = FastNotSep Int QuantKind
  | FastNotTwoSeps Int Int QuantKind
  | FastAny Int (Maybe Int) QuantKind
  | FastAsciiBitset Bitset128 Boolean Int (Maybe Int) QuantKind
  | FastLiterals (Array (Array Int)) Boolean
  | FastGeneral RegexNode

type CompiledMatcher =
  { fast :: FastMatcher
  , ast :: RegexNode
  , utf8 :: Boolean
  , caseInsensitive :: Boolean
  , hasLookaround :: Boolean
  }

fastMatcherKindName :: CompiledMatcher -> String
fastMatcherKindName m = case m.fast of
  FastNotSep _ _ -> "FastNotSep"
  FastNotTwoSeps _ _ _ -> "FastNotTwoSeps"
  FastAny _ _ _ -> "FastAny"
  FastAsciiBitset _ _ _ _ _ -> "FastAsciiBitset"
  FastLiterals _ _ -> "FastLiterals"
  FastGeneral _ -> "FastGeneral"

compileMatcher :: String -> Boolean -> Boolean -> Either String CompiledMatcher
compileMatcher pat utf8 ci = do
  ast <- parseRegex pat utf8
  let hasLook = nodeHasLookaround ast
  let fast = classifyFast ast utf8 ci
  Right { fast, ast, utf8, caseInsensitive: ci, hasLookaround: hasLook }

compileMatcherNoLookaround :: String -> Boolean -> Boolean -> Either String CompiledMatcher
compileMatcherNoLookaround pat utf8 ci = do
  rawAst <- parseRegex pat utf8
  let ast = stripLookarounds rawAst
  let fast = classifyFast ast utf8 ci
  Right { fast, ast, utf8, caseInsensitive: ci, hasLookaround: false }

stripLookarounds :: RegexNode -> RegexNode
stripLookarounds = case _ of
  RLook _ _ -> REmpty
  RSeq xs -> simplifySeq (map stripLookarounds xs)
  RAlt xs -> RAlt (map stripLookarounds xs)
  RRepeat inner lo hi q -> RRepeat (stripLookarounds inner) lo hi q
  RGroup flag inner -> RGroup flag (stripLookarounds inner)
  other -> other

nodeHasLookaround :: RegexNode -> Boolean
nodeHasLookaround = case _ of
  RLook _ _ -> true
  RSeq xs -> Array.any nodeHasLookaround xs
  RAlt xs -> Array.any nodeHasLookaround xs
  RRepeat inner _ _ _ -> nodeHasLookaround inner
  RGroup _ inner -> nodeHasLookaround inner
  _ -> false

-- | Classify common Symfony route requirement ASTs into zero-VM FastMatchers.
classifyFast :: RegexNode -> Boolean -> Boolean -> FastMatcher
classifyFast root utf8 ci = go root ci
  where
  go node curCi = case unwrapTrivial node of
    RGroup ForceInsensitive inner -> go inner true
    RGroup ForceSensitive inner -> go inner false
    RRepeat inner 1 Nothing q ->
      case unwrapTrivial inner of
        RAny -> FastAny 1 Nothing q
        RClass true [ CcChar c ] | not curCi -> FastNotSep c q
        RClass true [ CcChar c1, CcChar c2 ] | not curCi -> FastNotTwoSeps c1 c2 q
        other -> case trySingleCharClass other utf8 curCi of
          Just { bs, nonAscii } -> FastAsciiBitset bs nonAscii 1 Nothing q
          Nothing -> FastGeneral root
    RRepeat inner lo hi q ->
      case unwrapTrivial inner of
        RAny -> FastAny lo hi q
        other -> case trySingleCharClass other utf8 curCi of
          Just { bs, nonAscii } -> FastAsciiBitset bs nonAscii lo hi q
          Nothing -> FastGeneral root
    RAny -> FastAny 1 (Just 1) Possessive
    other ->
      case tryLiteralAlternation other of
        Just lits -> FastLiterals lits curCi
        Nothing ->
          case trySingleCharClass other utf8 curCi of
            Just { bs, nonAscii } -> FastAsciiBitset bs nonAscii 1 (Just 1) Possessive
            Nothing -> FastGeneral root

unwrapTrivial :: RegexNode -> RegexNode
unwrapTrivial = case _ of
  RGroup KeepCase inner -> unwrapTrivial inner
  RSeq [ single ] -> unwrapTrivial single
  RAlt [ single ] -> unwrapTrivial single
  other -> other

tryLiteralAlternation :: RegexNode -> Maybe (Array (Array Int))
tryLiteralAlternation node = case unwrapTrivial node of
  RAlt branches -> traverseMaybe extractLiteral branches
  other -> case extractLiteral other of
    Just lit -> Just [ lit ]
    Nothing -> Nothing

extractLiteral :: RegexNode -> Maybe (Array Int)
extractLiteral node = case unwrapTrivial node of
  REmpty -> Just []
  RChar c -> Just [ c ]
  RSeq xs ->
    let
      go i acc
        | i >= Array.length xs = Just acc
        | otherwise = case Array.index xs i of
            Just x -> case extractLiteral x of
              Just part -> go (i + 1) (acc <> part)
              Nothing -> Nothing
            Nothing -> Just acc
    in
      go 0 []
  _ -> Nothing

traverseMaybe :: forall a b. (a -> Maybe b) -> Array a -> Maybe (Array b)
traverseMaybe f arr = go 0 []
  where
  len = Array.length arr
  go i acc
    | i >= len = Just acc
    | otherwise = case Array.index arr i of
        Just x -> case f x of
          Just y -> go (i + 1) (Array.snoc acc y)
          Nothing -> Nothing
        Nothing -> Just acc

trySingleCharClass :: RegexNode -> Boolean -> Boolean -> Maybe { bs :: Bitset128, nonAscii :: Boolean }
trySingleCharClass node utf8 ci = case unwrapTrivial node of
  RChar c | c >= 0 && c < 128 ->
    let
      bs0 = setBit128 c emptyBitset
      bs1 = if ci then setBit128 (flipAsciiCase c) bs0 else bs0
    in
      Just { bs: bs1, nonAscii: false }
  RClass neg items ->
    buildAsciiClassBitset neg items utf8 ci
  _ -> Nothing

buildAsciiClassBitset :: Boolean -> Array CharClassItem -> Boolean -> Boolean -> Maybe { bs :: Bitset128, nonAscii :: Boolean }
buildAsciiClassBitset neg items utf8 ci =
  let
    step acc item = case acc of
      Nothing -> Nothing
      Just { bs, nonAscii } -> case item of
        CcChar c ->
          if c >= 0 && c < 128 then
            let
              bs1 = setBit128 c bs
              bs2 = if ci then setBit128 (flipAsciiCase c) bs1 else bs1
            in
              Just { bs: bs2, nonAscii }
          else Nothing
        CcRange lo hi ->
          if lo >= 0 && hi < 128 && lo <= hi then
            Just { bs: addRange lo hi bs ci, nonAscii }
          else Nothing
        CcDigit pos ->
          if pos then Just { bs: addRange 48 57 bs false, nonAscii }
          else Just { bs: addInvertRange 48 57 bs, nonAscii: true }
        CcWord pos ->
          if pos then Just { bs: addWordBits bs, nonAscii }
          else Just { bs: addNonWordBits bs, nonAscii: true }
        CcSpace pos ->
          if pos then Just { bs: addSpaceBits bs, nonAscii }
          else Just { bs: addNonSpaceBits bs, nonAscii: true }
        CcPosix pcls pos ->
          if pos then Just { bs: addPosixBits pcls ci true bs, nonAscii }
          else Just { bs: addPosixBits pcls ci false bs, nonAscii: true }
        CcUnicodeProp _ _ ->
          if utf8 then Nothing else Nothing
  in
    case foldl step (Just { bs: emptyBitset, nonAscii: false }) items of
      Nothing -> Nothing
      Just { bs, nonAscii } ->
        if neg then Just { bs: invertBitset bs, nonAscii: not nonAscii }
        else Just { bs, nonAscii }

addRange :: Int -> Int -> Bitset128 -> Boolean -> Bitset128
addRange lo hi bs ci = go lo bs
  where
  go c acc
    | c > hi = acc
    | otherwise =
        let
          acc1 = setBit128 c acc
          acc2 = if ci then setBit128 (flipAsciiCase c) acc1 else acc1
        in
          go (c + 1) acc2

addInvertRange :: Int -> Int -> Bitset128 -> Bitset128
addInvertRange lo hi bs = go 0 bs
  where
  go c acc
    | c >= 128 = acc
    | c >= lo && c <= hi = go (c + 1) acc
    | otherwise = go (c + 1) (setBit128 c acc)

addWordBits :: Bitset128 -> Bitset128
addWordBits bs =
  setBit128 95 (addRange 97 122 (addRange 65 90 (addRange 48 57 bs false) false) false)

addNonWordBits :: Bitset128 -> Bitset128
addNonWordBits bs = go 0 bs
  where
  go c acc
    | c >= 128 = acc
    | isAsciiWord c = go (c + 1) acc
    | otherwise = go (c + 1) (setBit128 c acc)

addSpaceBits :: Bitset128 -> Bitset128
addSpaceBits bs =
  setBit128 32 (setBit128 9 (setBit128 10 (setBit128 13 (setBit128 12 (setBit128 11 bs)))))

addNonSpaceBits :: Bitset128 -> Bitset128
addNonSpaceBits bs = go 0 bs
  where
  go c acc
    | c >= 128 = acc
    | isAsciiSpace c = go (c + 1) acc
    | otherwise = go (c + 1) (setBit128 c acc)

addPosixBits :: PosixClass -> Boolean -> Boolean -> Bitset128 -> Bitset128
addPosixBits pcls ci positive bs = go 0 bs
  where
  go c acc
    | c >= 128 = acc
    | otherwise =
        let m = matchPosixClass pcls ci c
        in
          if (if positive then m else not m) then go (c + 1) (setBit128 c acc)
          else go (c + 1) acc

flipAsciiCase :: Int -> Int
flipAsciiCase c
  | c >= 65 && c <= 90 = c + 32
  | c >= 97 && c <= 122 = c - 32
  | otherwise = c

-- | Fast single-result check for possessive FastMatchers (zero candidate array allocation).
matchPossessiveSingle :: CompiledMatcher -> Array Int -> Int -> Maybe Int
matchPossessiveSingle m input pos = case m.fast of
  FastNotSep sep Possessive ->
    let end = scanNotSep sep input pos
    in if end > pos then Just end else Nothing
  FastNotTwoSeps s1 s2 Possessive ->
    let end = scanNotTwoSeps s1 s2 input pos
    in if end > pos then Just end else Nothing
  FastAsciiBitset bs nonAscii lo hi Possessive ->
    let end = scanBitset bs nonAscii hi input pos
    in if end - pos >= lo then Just end else Nothing
  FastAny lo hi Possessive ->
    let
      len = Array.length input
      maxEnd = case hi of
        Nothing -> len
        Just h -> min len (pos + h)
    in
      if maxEnd - pos >= lo then Just maxEnd else Nothing
  FastLiterals [ lit ] ci ->
    if matchLiteralAt lit ci input pos then Just (pos + Array.length lit) else Nothing
  _ -> Nothing

scanNotSep :: Int -> Array Int -> Int -> Int
scanNotSep sep input start = go start
  where
  len = Array.length input
  go i
    | i >= len = i
    | otherwise = case Array.index input i of
        Just c -> if c == sep then i else go (i + 1)
        Nothing -> i

scanNotTwoSeps :: Int -> Int -> Array Int -> Int -> Int
scanNotTwoSeps s1 s2 input start = go start
  where
  len = Array.length input
  go i
    | i >= len = i
    | otherwise = case Array.index input i of
        Just c -> if c == s1 || c == s2 then i else go (i + 1)
        Nothing -> i

scanBitset :: Bitset128 -> Boolean -> Maybe Int -> Array Int -> Int -> Int
scanBitset bs nonAscii mHi input start = go start
  where
  len = Array.length input
  limit = case mHi of
    Nothing -> len
    Just h -> min len (start + h)
  go i
    | i >= limit = i
    | otherwise = case Array.index input i of
        Just c ->
          let ok = if c < 128 then testBit128 bs c else nonAscii
          in if ok then go (i + 1) else i
        Nothing -> i

matchLiteralAt :: Array Int -> Boolean -> Array Int -> Int -> Boolean
matchLiteralAt lit ci input pos =
  if pos + lLen > iLen then false
  else go 0
  where
  lLen = Array.length lit
  iLen = Array.length input
  go j
    | j >= lLen = true
    | otherwise = case Array.index lit j, Array.index input (pos + j) of
        Just lc, Just ic ->
          if charsEq ci lc ic then go (j + 1) else false
        _, _ -> false

-- | Anchored full-string match (from index 0 to Array.length input).
matchFull :: CompiledMatcher -> Array Int -> Boolean
matchFull m input =
  let len = Array.length input
  in
    case m.fast of
      FastNotSep sep _ ->
        len >= 1 && scanNotSep sep input 0 == len
      FastNotTwoSeps s1 s2 _ ->
        len >= 1 && scanNotTwoSeps s1 s2 input 0 == len
      FastAny lo hi _ ->
        len >= lo && (case hi of
          Nothing -> true
          Just h -> len <= h)
      FastAsciiBitset bs nonAscii lo hi _ ->
        len >= lo
          && (case hi of
                Nothing -> true
                Just h -> len <= h)
          && scanBitset bs nonAscii Nothing input 0 == len
      FastLiterals lits ci ->
        Array.any (\lit -> Array.length lit == len && matchLiteralAt lit ci input 0) lits
      FastGeneral ast ->
        if not m.hasLookaround then
          nfaMatchFull ast m.caseInsensitive input
        else
          Array.elem len (evalNode ast m.caseInsensitive input 0)

-- | Returns all valid end indices starting at pos, in PCRE priority order.
matchAt :: CompiledMatcher -> Array Int -> Int -> Array Int
matchAt m input pos = case m.fast of
  FastNotSep sep q ->
    let maxEnd = scanNotSep sep input pos
    in expandRange (pos + 1) maxEnd q
  FastNotTwoSeps s1 s2 q ->
    let maxEnd = scanNotTwoSeps s1 s2 input pos
    in expandRange (pos + 1) maxEnd q
  FastAny lo hi q ->
    let
      len = Array.length input
      minEnd = pos + lo
      maxEnd = case hi of
        Nothing -> len
        Just h -> min len (pos + h)
    in
      expandRange minEnd maxEnd q
  FastAsciiBitset bs nonAscii lo hi q ->
    let
      minEnd = pos + lo
      maxEnd = scanBitset bs nonAscii hi input pos
    in
      expandRange minEnd maxEnd q
  FastLiterals lits ci ->
    ST.run do
      out <- STArray.new
      let n = Array.length lits
      ST.for 0 n \i ->
        case Array.index lits i of
          Just lit ->
            when (matchLiteralAt lit ci input pos) do
              void (STArray.push (pos + Array.length lit) out)
          Nothing -> pure unit
      STArray.unsafeFreeze out
  FastGeneral ast ->
    evalNode ast m.caseInsensitive input pos

expandRange :: Int -> Int -> QuantKind -> Array Int
expandRange minEnd maxEnd q
  | maxEnd < minEnd = []
  | otherwise = case q of
      Possessive -> [ maxEnd ]
      Greedy -> ST.run do
        out <- STArray.new
        let cnt = maxEnd - minEnd + 1
        ST.for 0 cnt \k ->
          void (STArray.push (maxEnd - k) out)
        STArray.unsafeFreeze out
      Lazy -> ST.run do
        out <- STArray.new
        ST.for minEnd (maxEnd + 1) \k ->
          void (STArray.push k out)
        STArray.unsafeFreeze out

-- | Deduplicated ordered backtracking evaluator (PCRE priority semantics).
-- | Uses explicit heap stacks and visited-state memoization in evalSeq and evalRepeat
-- | for stack safety and polynomial-time protection against catastrophic backtracking (ReDoS).
evalNode :: RegexNode -> Boolean -> Array Int -> Int -> Array Int
evalNode node ci input pos = case node of
  REmpty -> [ pos ]
  RChar expected ->
    case Array.index input pos of
      Just c | charsEq ci expected c -> [ pos + 1 ]
      _ -> []
  RAny ->
    if pos < Array.length input then [ pos + 1 ] else []
  RClass neg items ->
    case Array.index input pos of
      Just c | matchClass neg items ci c -> [ pos + 1 ]
      _ -> []
  RAnchor kind ->
    if matchAnchor kind input pos then [ pos ] else []
  RGroup flag inner ->
    let
      ci' = case flag of
        KeepCase -> ci
        ForceInsensitive -> true
        ForceSensitive -> false
    in
      evalNode inner ci' input pos
  RLook kind inner ->
    let
      matched = case kind of
        PosLookahead -> not (Array.null (evalNode inner ci input pos))
        NegLookahead -> Array.null (evalNode inner ci input pos)
        PosLookbehind -> matchLookbehind inner ci input pos
        NegLookbehind -> not (matchLookbehind inner ci input pos)
    in
      if matched then [ pos ] else []
  RSeq nodes ->
    evalSeq nodes ci input pos
  RAlt branches ->
    dedupPositions (Array.length input) (Array.concatMap (\b -> evalNode b ci input pos) branches)
  RRepeat inner lo hi q ->
    evalRepeat inner lo hi q ci input pos

data SeqFrame = SeqFrame Int Int

emitUniquePos :: forall h. Int -> STArray.STArray h Boolean -> STArray.STArray h Int -> ST.ST h Unit
emitUniquePos pos emitted out = do
  mSeen <- STArray.peek pos emitted
  when (mSeen /= Just true) do
    void (STArray.poke pos true emitted)
    void (STArray.push pos out)

evalSeq :: Array RegexNode -> Boolean -> Array Int -> Int -> Array Int
evalSeq nodes ci input startPos =
  let nNodes = Array.length nodes
  in
    if nNodes == 0 then [ startPos ]
    else if nNodes == 1 then
      case Array.index nodes 0 of
        Just n0 -> evalNode n0 ci input startPos
        Nothing -> [ startPos ]
    else
      let
        stride = Array.length input + 1
        tableSize = nNodes * stride
        useVisited = tableSize <= 262144
      in
        ST.run do
          emitted <- STArray.unsafeThaw (Array.replicate stride false)
          visited <- STArray.unsafeThaw (if useVisited then Array.replicate tableSize false else [])
          stack <- STArray.unsafeThaw [ SeqFrame 0 startPos ]
          out <- STArray.new
          ST.while ((_ > 0) <$> STArray.length stack) do
            mTop <- STArray.pop stack
            case mTop of
              Nothing -> pure unit
              Just (SeqFrame idx pos) ->
                if idx >= nNodes then
                  emitUniquePos pos emitted out
                else do
                  let vKey = idx * stride + pos
                  already <-
                    if useVisited then do
                      mv <- STArray.peek vKey visited
                      pure (mv == Just true)
                    else pure false
                  when (not already) do
                    when useVisited do
                      void (STArray.poke vKey true visited)
                    case Array.index nodes idx of
                      Nothing -> pure unit
                      Just nd -> do
                        let nextPositions = evalNode nd ci input pos
                        let nNext = Array.length nextPositions
                        ST.for 0 nNext \k -> do
                          let revIdx = nNext - 1 - k
                          case Array.index nextPositions revIdx of
                            Just np -> void (STArray.push (SeqFrame (idx + 1) np) stack)
                            Nothing -> pure unit
          STArray.unsafeFreeze out

data RepeatFrame
  = RepExplore Int Int
  | RepEmit Int

evalRepeat :: RegexNode -> Int -> Maybe Int -> QuantKind -> Boolean -> Array Int -> Int -> Array Int
evalRepeat inner lo mHi q ci input startPos =
  case q of
    Possessive ->
      case matchPossessiveRepeat of
        Just endPos -> [ endPos ]
        Nothing -> []
    Greedy -> evalRepeatDfs true
    Lazy -> evalRepeatDfs false
  where
  canMore count = case mHi of
    Nothing -> true
    Just h -> count < h

  matchPossessiveRepeat = ST.run do
    countRef <- STRef.new 0
    posRef <- STRef.new startPos
    doneRef <- STRef.new false
    resRef <- STRef.new Nothing
    ST.while (not <$> STRef.read doneRef) do
      count <- STRef.read countRef
      pos <- STRef.read posRef
      if canMore count then
        case Array.index (evalNode inner ci input pos) 0 of
          Just nextPos | nextPos > pos -> do
            void (STRef.write (count + 1) countRef)
            void (STRef.write nextPos posRef)
          Just nextPos -> do
            void (STRef.write (Just nextPos) resRef)
            void (STRef.write true doneRef)
          Nothing -> do
            when (count >= lo) do
              void (STRef.write (Just pos) resRef)
            void (STRef.write true doneRef)
      else do
        when (count >= lo) do
          void (STRef.write (Just pos) resRef)
        void (STRef.write true doneRef)
    STRef.read resRef

  evalRepeatDfs isGreedy =
    let
      stride = Array.length input + 1
      isUnbounded = case mHi of
        Nothing -> true
        Just _ -> false
      maxEff = case mHi of
        Nothing -> lo
        Just hi -> hi
      tableSize = (maxEff + 1) * stride
      useVisited = tableSize <= 262144
    in
      ST.run do
        emitted <- STArray.unsafeThaw (Array.replicate stride false)
        visited <- STArray.unsafeThaw (if useVisited then Array.replicate tableSize false else [])
        stack <- STArray.unsafeThaw [ RepExplore 0 startPos ]
        out <- STArray.new
        ST.while ((_ > 0) <$> STArray.length stack) do
          mTop <- STArray.pop stack
          case mTop of
            Nothing -> pure unit
            Just (RepEmit p) -> emitUniquePos p emitted out
            Just (RepExplore count pos) -> do
              let eff = if isUnbounded then min count lo else count
              let vKey = eff * stride + pos
              already <-
                if useVisited then do
                  mv <- STArray.peek vKey visited
                  pure (mv == Just true)
                else pure false
              when (not already) do
                when useVisited do
                  void (STArray.poke vKey true visited)
                when (isGreedy && count >= lo) do
                  void (STArray.push (RepEmit pos) stack)
                when (canMore count) do
                  let steps = evalNode inner ci input pos
                  let nSteps = Array.length steps
                  ST.for 0 nSteps \k -> do
                    let revIdx = nSteps - 1 - k
                    case Array.index steps revIdx of
                      Nothing -> pure unit
                      Just nextPos ->
                        if nextPos > pos then
                          void (STArray.push (RepExplore (count + 1) nextPos) stack)
                        else if count + 1 < lo then
                          void (STArray.push (RepExplore (count + 1) pos) stack)
                        else if count + 1 == lo then
                          void (STArray.push (RepEmit pos) stack)
                        else pure unit
                when (not isGreedy && count >= lo) do
                  void (STArray.push (RepEmit pos) stack)
        STArray.unsafeFreeze out

matchLookbehind :: RegexNode -> Boolean -> Array Int -> Int -> Boolean
matchLookbehind inner ci input targetPos = go targetPos
  where
  go startPos
    | startPos < 0 = false
    | otherwise =
        let ends = evalNode inner ci input startPos
        in if Array.elem targetPos ends then true else go (startPos - 1)

-- | Thompson NFA simulation for guaranteed polynomial-time anchored full matches
-- | when there are no lookarounds (immune to catastrophic backtracking / ReDoS).
data NfaInstr
  = NChar Int Boolean
  | NAny
  | NClass Boolean (Array CharClassItem) Boolean
  | NAnchor AnchorKind
  | NJump Int
  | NSplit Int Int
  | NMatch

nfaMatchFull :: RegexNode -> Boolean -> Array Int -> Boolean
nfaMatchFull root ci input =
  let
    prog = compileNfa root ci
    len = Array.length input
    nStates = Array.length prog
    initStates = epsilonClosure prog input 0 nStates [ 0 ]
    finalStates = stepAll prog input len nStates initStates
  in
    Array.any (\st -> case Array.index prog st of
      Just NMatch -> true
      _ -> false) finalStates

stepAll :: Array NfaInstr -> Array Int -> Int -> Int -> Array Int -> Array Int
stepAll prog input len nStates initStates = ST.run do
  statesRef <- STRef.new initStates
  posRef <- STRef.new 0
  ST.while
    (do
      p <- STRef.read posRef
      st <- STRef.read statesRef
      pure (p < len && not (Array.null st)))
    do
      pos <- STRef.read posRef
      states <- STRef.read statesRef
      case Array.index input pos of
        Nothing -> void (STRef.write len posRef)
        Just ch -> do
          out <- STArray.new
          let n = Array.length states
          ST.for 0 n \i ->
            case Array.index states i of
              Just st ->
                case Array.index prog st of
                  Just (NChar expected ci') | charsEq ci' expected ch ->
                    void (STArray.push (st + 1) out)
                  Just NAny ->
                    void (STArray.push (st + 1) out)
                  Just (NClass neg items ci') | matchClass neg items ci' ch ->
                    void (STArray.push (st + 1) out)
                  _ -> pure unit
              Nothing -> pure unit
          nextRaw <- STArray.unsafeFreeze out
          let nextClosed = epsilonClosure prog input (pos + 1) nStates nextRaw
          void (STRef.write nextClosed statesRef)
          void (STRef.write (pos + 1) posRef)
  STRef.read statesRef

epsilonClosure :: Array NfaInstr -> Array Int -> Int -> Int -> Array Int -> Array Int
epsilonClosure prog input pos nStates seeds = ST.run do
  visited <- STArray.unsafeThaw (Array.replicate nStates false)
  stack <- STArray.unsafeThaw seeds
  out <- STArray.new
  ST.while ((_ > 0) <$> STArray.length stack) do
    mTop <- STArray.pop stack
    case mTop of
      Nothing -> pure unit
      Just st -> do
        mSeen <- STArray.peek st visited
        case mSeen of
          Just true -> pure unit
          _ -> do
            void (STArray.poke st true visited)
            case Array.index prog st of
              Just (NJump target) -> void (STArray.push target stack)
              Just (NSplit a b) -> do
                void (STArray.push b stack)
                void (STArray.push a stack)
              Just (NAnchor kind) ->
                when (matchAnchor kind input pos) do
                  void (STArray.push (st + 1) stack)
              Just _ -> void (STArray.push st out)
              Nothing -> pure unit
  STArray.unsafeFreeze out

compileNfa :: RegexNode -> Boolean -> Array NfaInstr
compileNfa root rootCi = ST.run do
  code <- STArray.new
  let
    emit instr = do
      idx <- STArray.length code
      void (STArray.push instr code)
      pure idx

    patch idx instr = void (STArray.poke idx instr code)

    compileNode ci = case _ of
      REmpty -> pure unit
      RChar c -> void (emit (NChar c ci))
      RAny -> void (emit NAny)
      RClass neg items -> void (emit (NClass neg items ci))
      RAnchor kind -> void (emit (NAnchor kind))
      RLook _ _ -> pure unit
      RGroup flag inner ->
        let
          ci' = case flag of
            KeepCase -> ci
            ForceInsensitive -> true
            ForceSensitive -> false
        in
          compileNode ci' inner
      RSeq nodes -> do
        let n = Array.length nodes
        ST.for 0 n \i ->
          case Array.index nodes i of
            Just nd -> compileNode ci nd
            Nothing -> pure unit
        pure unit
      RAlt branches -> do
        let n = Array.length branches
        if n == 0 then pure unit
        else if n == 1 then
          case Array.index branches 0 of
            Just b -> compileNode ci b
            Nothing -> pure unit
        else do
          endJumps <- STArray.new
          ST.for 0 (n - 1) \i ->
            case Array.index branches i of
              Just b -> do
                splitIdx <- emit (NSplit 0 0)
                bStart <- STArray.length code
                compileNode ci b
                jmpIdx <- emit (NJump 0)
                void (STArray.push jmpIdx endJumps)
                nextStart <- STArray.length code
                patch splitIdx (NSplit bStart nextStart)
              Nothing -> pure unit
          case Array.index branches (n - 1) of
            Just lastB -> compileNode ci lastB
            Nothing -> pure unit
          endIdx <- STArray.length code
          jumps <- STArray.unsafeFreeze endJumps
          let nj = Array.length jumps
          ST.for 0 nj \j ->
            case Array.index jumps j of
              Just jIdx -> patch jIdx (NJump endIdx)
              Nothing -> pure unit
          pure unit
      RRepeat inner lo mHi _ -> do
        ST.for 0 lo \_ -> compileNode ci inner
        case mHi of
          Nothing -> do
            loopStart <- STArray.length code
            splitIdx <- emit (NSplit 0 0)
            bodyStart <- STArray.length code
            compileNode ci inner
            void (emit (NJump loopStart))
            afterLoop <- STArray.length code
            patch splitIdx (NSplit bodyStart afterLoop)
          Just hi -> do
            let optCount = max 0 (hi - lo)
            ST.for 0 optCount \_ -> do
              splitIdx <- emit (NSplit 0 0)
              bodyStart <- STArray.length code
              compileNode ci inner
              afterOpt <- STArray.length code
              patch splitIdx (NSplit bodyStart afterOpt)
            pure unit
  compileNode rootCi root
  void (emit NMatch)
  STArray.unsafeFreeze code

dedupPositions :: Int -> Array Int -> Array Int
dedupPositions maxPos arr =
  let n = Array.length arr
  in
    if n <= 1 then arr
    else ST.run do
      seen <- STArray.unsafeThaw (Array.replicate (maxPos + 1) false)
      out <- STArray.new
      ST.for 0 n \i ->
        case Array.index arr i of
          Just x -> emitUniquePos x seen out
          Nothing -> pure unit
      STArray.unsafeFreeze out

-- | Character and Unicode property predicates.

charsEq :: Boolean -> Int -> Int -> Boolean
charsEq ci a b
  | a == b = true
  | not ci = false
  | otherwise = toLowerCp a == toLowerCp b

toLowerCp :: Int -> Int
toLowerCp c
  | c >= 65 && c <= 90 = c + 32
  | c >= 0xC0 && c <= 0xD6 = c + 32
  | c >= 0xD8 && c <= 0xDE = c + 32
  | c >= 0x0100 && c <= 0x012E && (c .&. 1) == 0 = c + 1
  | c >= 0x0132 && c <= 0x0136 && (c .&. 1) == 0 = c + 1
  | c >= 0x0139 && c <= 0x0147 && (c .&. 1) == 1 = c + 1
  | c >= 0x014A && c <= 0x0176 && (c .&. 1) == 0 = c + 1
  | c >= 0x0179 && c <= 0x017D && (c .&. 1) == 1 = c + 1
  | c >= 0x0391 && c <= 0x03A1 = c + 32
  | c >= 0x03A3 && c <= 0x03AB = c + 32
  | c >= 0x0410 && c <= 0x042F = c + 32
  | c >= 0x1E00 && c <= 0x1EFE && (c .&. 1) == 0 = c + 1
  | otherwise = c

toUpperCp :: Int -> Int
toUpperCp c
  | c >= 97 && c <= 122 = c - 32
  | c >= 0xE0 && c <= 0xF6 = c - 32
  | c >= 0xF8 && c <= 0xFE = c - 32
  | c >= 0x0101 && c <= 0x012F && (c .&. 1) == 1 = c - 1
  | c >= 0x0133 && c <= 0x0137 && (c .&. 1) == 1 = c - 1
  | c >= 0x013A && c <= 0x0148 && (c .&. 1) == 0 = c - 1
  | c >= 0x014B && c <= 0x0177 && (c .&. 1) == 1 = c - 1
  | c >= 0x017A && c <= 0x017E && (c .&. 1) == 0 = c - 1
  | c >= 0x03B1 && c <= 0x03C1 = c - 32
  | c >= 0x03C3 && c <= 0x03CB = c - 32
  | c >= 0x0430 && c <= 0x044F = c - 32
  | c >= 0x1E01 && c <= 0x1EFF && (c .&. 1) == 1 = c - 1
  | otherwise = c

matchClass :: Boolean -> Array CharClassItem -> Boolean -> Int -> Boolean
matchClass neg items ci ch =
  let matched = Array.any (\it -> matchClassItem it ci ch) items
  in if neg then not matched else matched

matchClassItem :: CharClassItem -> Boolean -> Int -> Boolean
matchClassItem item ci ch = case item of
  CcChar expected -> charsEq ci expected ch
  CcRange lo hi ->
    if ch >= lo && ch <= hi then true
    else if ci then
      let
        lc = toLowerCp ch
        uc = toUpperCp ch
      in
        (lc >= lo && lc <= hi) || (uc >= lo && uc <= hi)
    else false
  CcDigit pos ->
    let isD = ch >= 48 && ch <= 57
    in if pos then isD else not isD
  CcWord pos ->
    let isW = isAsciiWord ch
    in if pos then isW else not isW
  CcSpace pos ->
    let isS = isAsciiSpace ch
    in if pos then isS else not isS
  CcPosix pcls pos ->
    let ok = matchPosixClass pcls ci ch
    in if pos then ok else not ok
  CcUnicodeProp prop pos ->
    let ok = matchUnicodeProp prop ch
    in if pos then ok else not ok

matchPosixClass :: PosixClass -> Boolean -> Int -> Boolean
matchPosixClass pcls ci c = case pcls of
  PosixDigit -> c >= 48 && c <= 57
  PosixAlpha -> (c >= 65 && c <= 90) || (c >= 97 && c <= 122)
  PosixAlnum -> (c >= 48 && c <= 57) || (c >= 65 && c <= 90) || (c >= 97 && c <= 122)
  PosixXdigit -> (c >= 48 && c <= 57) || (c >= 65 && c <= 70) || (c >= 97 && c <= 102)
  PosixLower -> (c >= 97 && c <= 122) || (ci && c >= 65 && c <= 90)
  PosixUpper -> (c >= 65 && c <= 90) || (ci && c >= 97 && c <= 122)
  PosixSpace -> isAsciiSpace c
  PosixBlank -> c == 32 || c == 9
  PosixWord -> isAsciiWord c
  PosixAscii -> c >= 0 && c <= 127
  PosixCntrl -> (c >= 0 && c <= 31) || c == 127
  PosixGraph -> c >= 33 && c <= 126
  PosixPrint -> c >= 32 && c <= 126
  PosixPunct -> (c >= 33 && c <= 47) || (c >= 58 && c <= 64) || (c >= 91 && c <= 96) || (c >= 123 && c <= 126)

isAsciiWord :: Int -> Boolean
isAsciiWord c =
  (c >= 48 && c <= 57)
    || (c >= 65 && c <= 90)
    || (c >= 97 && c <= 122)
    || c == 95

isWordCodePoint :: Int -> Boolean
isWordCodePoint c = isAsciiWord c || c >= 0x80

isAsciiSpace :: Int -> Boolean
isAsciiSpace c = c == 32 || c == 9 || c == 10 || c == 13 || c == 12 || c == 11

matchUnicodeProp :: UnicodeProp -> Int -> Boolean
matchUnicodeProp prop c = case prop of
  PropUpperLetter -> isUnicodeLu c
  PropLowerLetter -> isUnicodeLl c
  PropLetter -> isUnicodeL c
  PropMark -> isUnicodeM c
  PropNumber -> isUnicodeN c
  PropSeparator -> isUnicodeZ c
  PropPunct -> isUnicodeP c
  PropSymbol -> isUnicodeS c

matchAnchor :: AnchorKind -> Array Int -> Int -> Boolean
matchAnchor kind input pos = case kind of
  AnchorStart -> pos == 0
  AnchorEnd -> pos == Array.length input
  AnchorWordBound -> isWordAt input (pos - 1) /= isWordAt input pos
  AnchorNotWordBound -> isWordAt input (pos - 1) == isWordAt input pos
  where
  isWordAt arr idx = case Array.index arr idx of
    Just c -> isAsciiWord c
    Nothing -> false

-- | Recursive-descent PCRE-subset regex parser.

type ParseResult a = Either String { val :: a, next :: Int }

data AtomOrFlag
  = ParsedAtom RegexNode
  | ParsedFlag CaseFlag

parseRegex :: String -> Boolean -> Either String RegexNode
parseRegex pat utf8 =
  let
    units = if utf8 then stringToCodePoints pat else stringToUtf8Bytes pat
    len = Array.length units
  in
    case parseAlt units len 0 false KeepCase of
      Left err -> Left err
      Right r ->
        if r.next == len then Right r.val
        else Left ("Unexpected trailing token at offset " <> show r.next)

parseAlt :: Array Int -> Int -> Int -> Boolean -> CaseFlag -> ParseResult RegexNode
parseAlt u len start inGroup initFlag =
  case parseSeq u len start inGroup initFlag of
    Left err -> Left err
    Right first -> loop first.next [ first.val ] first.endFlag
  where
  loop pos acc curFlag
    | pos < len && Array.index u pos == Just 124 = -- '|'
        case parseSeq u len (pos + 1) inGroup curFlag of
          Left err -> Left err
          Right nxt -> loop nxt.next (Array.snoc acc nxt.val) nxt.endFlag
    | otherwise =
        let
          node = case acc of
            [ single ] -> single
            many -> RAlt many
        in
          Right { val: node, next: pos }

parseSeq :: Array Int -> Int -> Int -> Boolean -> CaseFlag -> Either String { val :: RegexNode, next :: Int, endFlag :: CaseFlag }
parseSeq u len start inGroup initFlag = loop start [] initFlag
  where
  loop pos acc curFlag
    | pos >= len = Right { val: simplifySeq acc, next: pos, endFlag: curFlag }
    | otherwise = case Array.index u pos of
        Nothing -> Right { val: simplifySeq acc, next: pos, endFlag: curFlag }
        Just c
          | c == 124 -> Right { val: simplifySeq acc, next: pos, endFlag: curFlag } -- '|'
          | inGroup && c == 41 -> Right { val: simplifySeq acc, next: pos, endFlag: curFlag } -- ')'
          | otherwise ->
              case parseAtomOrFlag u len pos of
                Left err -> Left err
                Right atomRes -> case atomRes.val of
                  ParsedFlag newFlag ->
                    if hasQuantifierAt u len atomRes.next then
                      Left ("Quantifier does not follow a repeatable item at offset " <> show atomRes.next)
                    else
                      let nextFlag = if newFlag == KeepCase then curFlag else newFlag
                      in loop atomRes.next acc nextFlag
                  ParsedAtom atom ->
                    case parseQuantifier u len atomRes.next atom of
                      Left err -> Left err
                      Right quantRes ->
                        let wrapped = applyCaseFlag curFlag quantRes.val
                        in loop quantRes.next (Array.snoc acc wrapped) curFlag

applyCaseFlag :: CaseFlag -> RegexNode -> RegexNode
applyCaseFlag flag node = case flag of
  KeepCase -> node
  _ -> case node of
    RGroup ForceInsensitive _ -> node
    RGroup ForceSensitive _ -> node
    REmpty -> node
    RAnchor _ -> node
    _ -> RGroup flag node

hasQuantifierAt :: Array Int -> Int -> Int -> Boolean
hasQuantifierAt u len pos
  | pos >= len = false
  | otherwise = case Array.index u pos of
      Just 42 -> true -- '*'
      Just 43 -> true -- '+'
      Just 63 -> true -- '?'
      Just 123 -> case parseBraces u len (pos + 1) of
        BraceNotQuant -> false
        _ -> true
      _ -> false

simplifySeq :: Array RegexNode -> RegexNode
simplifySeq nodes =
  let nonEmpty = Array.filter (\n -> n /= REmpty) nodes
  in
    case nonEmpty of
      [] -> REmpty
      [ single ] -> single
      many -> RSeq many

parseAtomOrFlag :: Array Int -> Int -> Int -> ParseResult AtomOrFlag
parseAtomOrFlag u len pos = case Array.index u pos of
  Nothing -> Left "Unexpected end of regex"
  Just c
    | c == 42 || c == 43 || c == 63 ->
        Left ("Quantifier does not follow a repeatable item at offset " <> show pos)
    | c == 123 -> -- '{'
        case parseBraces u len (pos + 1) of
          BraceOk _ -> Left ("Quantifier does not follow a repeatable item at offset " <> show pos)
          BraceErr err -> Left err
          BraceNotQuant -> Right { val: ParsedAtom (RChar 123), next: pos + 1 }
    | c == 46 -> Right { val: ParsedAtom RAny, next: pos + 1 } -- '.'
    | c == 94 -> Right { val: ParsedAtom (RAnchor AnchorStart), next: pos + 1 } -- '^'
    | c == 36 -> Right { val: ParsedAtom (RAnchor AnchorEnd), next: pos + 1 } -- '$'
    | c == 91 -> -- '['
        case parseCharClass u len (pos + 1) of
          Left err -> Left err
          Right r -> Right { val: ParsedAtom r.val, next: r.next }
    | c == 40 -> parseGroup u len (pos + 1) -- '('
    | c == 92 -> -- '\'
        case parseEscapeAtom u len (pos + 1) of
          Left err -> Left err
          Right r -> Right { val: ParsedAtom r.val, next: r.next }
    | c == 41 -> Left ("Unmatched ')' at offset " <> show pos)
    | otherwise -> Right { val: ParsedAtom (RChar c), next: pos + 1 }

parseGroup :: Array Int -> Int -> Int -> ParseResult AtomOrFlag
parseGroup u len pos =
  if pos < len && Array.index u pos == Just 63 then -- '?'
    let p1 = pos + 1
    in
      case Array.index u p1 of
        Just 58 -> wrapAtom (parseGroupBody u len (p1 + 1) (\inner -> RGroup KeepCase inner)) -- (?:...)
        Just 61 -> wrapAtom (parseGroupBody u len (p1 + 1) (\inner -> RLook PosLookahead inner)) -- (?=...)
        Just 33 -> wrapAtom (parseGroupBody u len (p1 + 1) (\inner -> RLook NegLookahead inner)) -- (?!...)
        Just 60 -> -- (?<=...), (?<!...), (?<name>...)
          case Array.index u (p1 + 1) of
            Just 61 -> wrapAtom (parseGroupBody u len (p1 + 2) (\inner -> RLook PosLookbehind inner))
            Just 33 -> wrapAtom (parseGroupBody u len (p1 + 2) (\inner -> RLook NegLookbehind inner))
            _ ->
              case skipUntilChar u len (p1 + 1) 62 of -- '>'
                Just afterName -> wrapAtom (parseGroupBody u len afterName (\inner -> RGroup KeepCase inner))
                Nothing -> Left "Unterminated named group (?<...)"
        Just 80 -> -- (?P<name>...)
          if Array.index u (p1 + 1) == Just 60 then
            case skipUntilChar u len (p1 + 2) 62 of
              Just afterName -> wrapAtom (parseGroupBody u len afterName (\inner -> RGroup KeepCase inner))
              Nothing -> Left "Unterminated named group (?P<...>)"
          else Left "Unsupported (?P...) group syntax"
        Just 39 -> -- (?'name'...)
          case skipUntilChar u len (p1 + 1) 39 of
            Just afterName -> wrapAtom (parseGroupBody u len afterName (\inner -> RGroup KeepCase inner))
            Nothing -> Left "Unterminated named group (?'...')"
        Just c | isInlineFlagStart c ->
          parseInlineFlagGroup u len p1
        _ -> Left ("Unsupported group construct at offset " <> show pos)
  else
    wrapAtom (parseGroupBody u len pos (\inner -> RGroup KeepCase inner))
  where
  wrapAtom res = case res of
    Left err -> Left err
    Right r -> Right { val: ParsedAtom r.val, next: r.next }

isInlineFlagStart :: Int -> Boolean
isInlineFlagStart c =
  c == 105 -- 'i'
    || c == 115 -- 's'
    || c == 109 -- 'm'
    || c == 120 -- 'x'
    || c == 85 -- 'U'
    || c == 45 -- '-'

parseInlineFlagGroup :: Array Int -> Int -> Int -> ParseResult AtomOrFlag
parseInlineFlagGroup u len start = scan start false KeepCase
  where
  scan i inNeg flag
    | i >= len = Left "Unterminated inline flag group"
    | otherwise = case Array.index u i of
        Just 58 -> -- ':' scoped group (?flags:...)
          case parseGroupBody u len (i + 1) (\inner -> RGroup flag inner) of
            Left err -> Left err
            Right r -> Right { val: ParsedAtom r.val, next: r.next }
        Just 41 -> -- ')' bare inline flag (?flags)
          Right { val: ParsedFlag flag, next: i + 1 }
        Just 45 -> -- '-'
          if inNeg then Left "Duplicate '-' in inline flag group"
          else scan (i + 1) true flag
        Just 105 -> -- 'i'
          scan (i + 1) inNeg (if inNeg then ForceSensitive else ForceInsensitive)
        Just 115 -> scan (i + 1) inNeg flag -- 's'
        Just 109 -> scan (i + 1) inNeg flag -- 'm'
        Just 120 -> scan (i + 1) inNeg flag -- 'x'
        Just 85 -> scan (i + 1) inNeg flag -- 'U'
        _ -> Left ("Unsupported inline flag at offset " <> show i)

parseGroupBody :: Array Int -> Int -> Int -> (RegexNode -> RegexNode) -> ParseResult RegexNode
parseGroupBody u len start wrap = do
  body <- parseAlt u len start true KeepCase
  if body.next < len && Array.index u body.next == Just 41 then
    Right { val: wrap body.val, next: body.next + 1 }
  else
    Left "Unclosed group '('"

skipUntilChar :: Array Int -> Int -> Int -> Int -> Maybe Int
skipUntilChar u len start target = go start
  where
  go i
    | i >= len = Nothing
    | Array.index u i == Just target = Just (i + 1)
    | otherwise = go (i + 1)

parseEscapeAtom :: Array Int -> Int -> Int -> ParseResult RegexNode
parseEscapeAtom u len pos = case Array.index u pos of
  Nothing -> Left "Trailing backslash in regex"
  Just c
    | c == 48 -> Right { val: RChar 0, next: pos + 1 } -- \0
    | c >= 49 && c <= 57 -> Left ("Backreferences are not supported at offset " <> show pos) -- \1..\9
    | c == 100 -> Right { val: RClass false [ CcDigit true ], next: pos + 1 } -- \d
    | c == 68 -> Right { val: RClass false [ CcDigit false ], next: pos + 1 } -- \D
    | c == 119 -> Right { val: RClass false [ CcWord true ], next: pos + 1 } -- \w
    | c == 87 -> Right { val: RClass false [ CcWord false ], next: pos + 1 } -- \W
    | c == 115 -> Right { val: RClass false [ CcSpace true ], next: pos + 1 } -- \s
    | c == 83 -> Right { val: RClass false [ CcSpace false ], next: pos + 1 } -- \S
    | c == 65 -> Right { val: RAnchor AnchorStart, next: pos + 1 } -- \A
    | c == 122 -> Right { val: RAnchor AnchorEnd, next: pos + 1 } -- \z
    | c == 98 -> Right { val: RAnchor AnchorWordBound, next: pos + 1 } -- \b
    | c == 66 -> Right { val: RAnchor AnchorNotWordBound, next: pos + 1 } -- \B
    | c == 112 || c == 80 -> -- \p / \P
        let positive = c == 112
        in
          case parseUnicodePropEscape u len (pos + 1) of
            Right r -> Right { val: RClass false [ CcUnicodeProp r.val positive ], next: r.next }
            Left err -> Left err
    | otherwise ->
        case parseEscapedChar u len pos of
          Right r -> Right { val: RChar r.val, next: r.next }
          Left err -> Left err

parseUnicodePropEscape :: Array Int -> Int -> Int -> ParseResult UnicodeProp
parseUnicodePropEscape u len pos = case Array.index u pos of
  Nothing -> Left "Incomplete \\p escape"
  Just 123 -> -- '{'
    case skipUntilChar u len (pos + 1) 125 of -- '}'
      Nothing -> Left "Unterminated \\p{...}"
      Just afterBrace ->
        let
          nameCps = Array.slice (pos + 1) (afterBrace - 1) u
        in
          case decodePropName nameCps of
            Just p -> Right { val: p, next: afterBrace }
            Nothing -> Left "Unsupported Unicode property"
  Just c ->
    case decodePropName [ c ] of
      Just p -> Right { val: p, next: pos + 1 }
      Nothing -> Left "Unsupported Unicode property"

decodePropName :: Array Int -> Maybe UnicodeProp
decodePropName = case _ of
  [ 76 ] -> Just PropLetter -- L
  [ 76, 117 ] -> Just PropUpperLetter -- Lu
  [ 76, 108 ] -> Just PropLowerLetter -- Ll
  [ 77 ] -> Just PropMark -- M
  [ 78 ] -> Just PropNumber -- N
  [ 80 ] -> Just PropPunct -- P
  [ 83 ] -> Just PropSymbol -- S
  [ 90 ] -> Just PropSeparator -- Z
  _ -> Nothing

parseEscapedChar :: Array Int -> Int -> Int -> ParseResult Int
parseEscapedChar u len pos = case Array.index u pos of
  Nothing -> Left "Trailing backslash"
  Just c
    | c == 110 -> Right { val: 10, next: pos + 1 } -- \n
    | c == 114 -> Right { val: 13, next: pos + 1 } -- \r
    | c == 116 -> Right { val: 9, next: pos + 1 } -- \t
    | c == 102 -> Right { val: 12, next: pos + 1 } -- \f
    | c == 118 -> Right { val: 11, next: pos + 1 } -- \v
    | c == 120 -> -- \xHH or \x{HHHH}
        if Array.index u (pos + 1) == Just 123 then
          case skipUntilChar u len (pos + 2) 125 of
            Nothing -> Left "Unterminated \\x{...}"
            Just afterBrace ->
              case parseHexSlice u (pos + 2) (afterBrace - 1) of
                Just v -> Right { val: v, next: afterBrace }
                Nothing -> Left "Invalid hex in \\x{...}"
        else if pos + 2 < len then
          case parseHexSlice u (pos + 1) (pos + 3) of
            Just v -> Right { val: v, next: pos + 3 }
            Nothing -> Right { val: 120, next: pos + 1 }
        else Right { val: 120, next: pos + 1 }
    | otherwise -> Right { val: c, next: pos + 1 }

parseHexSlice :: Array Int -> Int -> Int -> Maybe Int
parseHexSlice u start end
  | start >= end = Nothing
  | otherwise = go start 0
  where
  go i acc
    | i >= end = Just acc
    | otherwise = case Array.index u i of
        Just c ->
          let d = hexDigit c
          in if d >= 0 then go (i + 1) (acc * 16 + d) else Nothing
        Nothing -> Nothing
  hexDigit c
    | c >= 48 && c <= 57 = c - 48
    | c >= 65 && c <= 70 = c - 55
    | c >= 97 && c <= 102 = c - 87
    | otherwise = -1

parseCharClass :: Array Int -> Int -> Int -> ParseResult RegexNode
parseCharClass u len start =
  loop p0 true []
  where
  isNeg = start < len && Array.index u start == Just 94 -- '^'
  p0 = if isNeg then start + 1 else start
  loop pos first acc
    | pos >= len = Left "Unclosed character class '['"
    | not first && Array.index u pos == Just 93 = -- ']'
        Right { val: RClass isNeg acc, next: pos + 1 }
    | otherwise =
        case parseClassAtom u len pos of
          Left err -> Left err
          Right itemRes ->
            case itemRes.val of
              CcChar c1 ->
                if itemRes.next + 1 < len
                  && Array.index u itemRes.next == Just 45 -- '-'
                  && Array.index u (itemRes.next + 1) /= Just 93 -- not followed by ']'
                then
                  case parseClassAtom u len (itemRes.next + 1) of
                    Left err -> Left err
                    Right endRes ->
                      case endRes.val of
                        CcChar c2 ->
                          if c1 <= c2 then
                            loop endRes.next false (Array.snoc acc (CcRange c1 c2))
                          else
                            Left "Reversed character class range"
                        otherEnd ->
                          loop endRes.next false (Array.snoc (Array.snoc (Array.snoc acc (CcChar c1)) (CcChar 45)) otherEnd)
                else
                  loop itemRes.next false (Array.snoc acc (CcChar c1))
              other ->
                loop itemRes.next false (Array.snoc acc other)

parseClassAtom :: Array Int -> Int -> Int -> ParseResult CharClassItem
parseClassAtom u len pos = case Array.index u pos of
  Nothing -> Left "Unexpected end of character class"
  Just 91 -> -- '[' check for POSIX [:name:] or [:^name:]
    if pos + 1 < len && Array.index u (pos + 1) == Just 58 then
      case parsePosixClass u len (pos + 2) of
        Just res -> res
        Nothing -> Right { val: CcChar 91, next: pos + 1 }
    else
      Right { val: CcChar 91, next: pos + 1 }
  Just 92 -> -- '\'
    case Array.index u (pos + 1) of
      Nothing -> Left "Trailing backslash in character class"
      Just c
        | c == 100 -> Right { val: CcDigit true, next: pos + 2 }
        | c == 68 -> Right { val: CcDigit false, next: pos + 2 }
        | c == 119 -> Right { val: CcWord true, next: pos + 2 }
        | c == 87 -> Right { val: CcWord false, next: pos + 2 }
        | c == 115 -> Right { val: CcSpace true, next: pos + 2 }
        | c == 83 -> Right { val: CcSpace false, next: pos + 2 }
        | c == 112 || c == 80 ->
            case parseUnicodePropEscape u len (pos + 2) of
              Right r -> Right { val: CcUnicodeProp r.val (c == 112), next: r.next }
              Left err -> Left err
        | otherwise ->
            case parseEscapedChar u len (pos + 1) of
              Right r -> Right { val: CcChar r.val, next: r.next }
              Left err -> Left err
  Just c -> Right { val: CcChar c, next: pos + 1 }

parsePosixClass :: Array Int -> Int -> Int -> Maybe (ParseResult CharClassItem)
parsePosixClass u len start =
  case findColonBracket start of
    Nothing -> Nothing
    Just closeColon ->
      let
        isNeg = start < closeColon && Array.index u start == Just 94 -- '^'
        nameStart = if isNeg then start + 1 else start
        nameSlice = Array.slice nameStart closeColon u
      in
        case decodePosixName nameSlice of
          Just pcls -> Just (Right { val: CcPosix pcls (not isNeg), next: closeColon + 2 })
          Nothing -> Just (Left "Unknown POSIX class name")
  where
  findColonBracket i
    | i + 1 >= len = Nothing
    | Array.index u i == Just 58 && Array.index u (i + 1) == Just 93 = Just i
    | Array.index u i == Just 93 = Nothing
    | otherwise = findColonBracket (i + 1)

decodePosixName :: Array Int -> Maybe PosixClass
decodePosixName = case _ of
  [ 97, 108, 110, 117, 109 ] -> Just PosixAlnum -- alnum
  [ 97, 108, 112, 104, 97 ] -> Just PosixAlpha -- alpha
  [ 97, 115, 99, 105, 105 ] -> Just PosixAscii -- ascii
  [ 98, 108, 97, 110, 107 ] -> Just PosixBlank -- blank
  [ 99, 110, 116, 114, 108 ] -> Just PosixCntrl -- cntrl
  [ 100, 105, 103, 105, 116 ] -> Just PosixDigit -- digit
  [ 103, 114, 97, 112, 104 ] -> Just PosixGraph -- graph
  [ 108, 111, 119, 101, 114 ] -> Just PosixLower -- lower
  [ 112, 114, 105, 110, 116 ] -> Just PosixPrint -- print
  [ 112, 117, 110, 99, 116 ] -> Just PosixPunct -- punct
  [ 115, 112, 97, 99, 101 ] -> Just PosixSpace -- space
  [ 117, 112, 112, 101, 114 ] -> Just PosixUpper -- upper
  [ 119, 111, 114, 100 ] -> Just PosixWord -- word
  [ 120, 100, 105, 103, 105, 116 ] -> Just PosixXdigit -- xdigit
  _ -> Nothing

parseQuantifier :: Array Int -> Int -> Int -> RegexNode -> ParseResult RegexNode
parseQuantifier u len pos atom
  | pos >= len = Right { val: atom, next: pos }
  | otherwise = case Array.index u pos of
      Just 42 -> checkRepeatable (finishQuant (pos + 1) 0 Nothing) -- '*'
      Just 43 -> checkRepeatable (finishQuant (pos + 1) 1 Nothing) -- '+'
      Just 63 -> checkRepeatable (finishQuant (pos + 1) 0 (Just 1)) -- '?'
      Just 123 -> -- '{m}', '{m,}', '{,n}', '{m,n}'
        case parseBraces u len (pos + 1) of
          BraceOk b -> checkRepeatable (finishQuant b.next b.lo b.hi)
          BraceErr err -> Left err
          BraceNotQuant -> Right { val: atom, next: pos }
      _ -> Right { val: atom, next: pos }
  where
  checkRepeatable res = case atom of
    RAnchor _ -> Left ("Quantifier does not follow a repeatable item at offset " <> show pos)
    _ -> res
  finishQuant afterBase lo hi =
    case Array.index u afterBase of
      Just 63 -> Right { val: RRepeat atom lo hi Lazy, next: afterBase + 1 } -- '?'
      Just 43 -> Right { val: RRepeat atom lo hi Possessive, next: afterBase + 1 } -- '+'
      _ -> Right { val: RRepeat atom lo hi Greedy, next: afterBase }

data BraceParse
  = BraceOk { lo :: Int, hi :: Maybe Int, next :: Int }
  | BraceErr String
  | BraceNotQuant

parseBraces :: Array Int -> Int -> Int -> BraceParse
parseBraces u len pos =
  if pos < len && Array.index u pos == Just 44 then -- '{,n}' -> {0,n}
    case readDec u len (pos + 1) of
      Nothing -> BraceNotQuant
      Just r2 ->
        if Array.index u r2.next == Just 125 then
          BraceOk { lo: 0, hi: Just r2.val, next: r2.next + 1 }
        else BraceNotQuant
  else
    case readDec u len pos of
      Nothing -> BraceNotQuant
      Just r1 ->
        case Array.index u r1.next of
          Just 125 -> BraceOk { lo: r1.val, hi: Just r1.val, next: r1.next + 1 } -- {m}
          Just 44 -> -- ','
            case Array.index u (r1.next + 1) of
              Just 125 -> BraceOk { lo: r1.val, hi: Nothing, next: r1.next + 2 } -- {m,}
              _ ->
                case readDec u len (r1.next + 1) of
                  Nothing -> BraceNotQuant
                  Just r2 ->
                    if Array.index u r2.next == Just 125 then
                      if r2.val >= r1.val then
                        BraceOk { lo: r1.val, hi: Just r2.val, next: r2.next + 1 }
                      else
                        BraceErr "Numbers out of order in {} quantifier"
                    else BraceNotQuant
          _ -> BraceNotQuant

readDec :: Array Int -> Int -> Int -> Maybe { val :: Int, next :: Int }
readDec u len start = go start 0 false
  where
  go i acc anyDigit
    | i >= len = if anyDigit then Just { val: acc, next: i } else Nothing
    | otherwise = case Array.index u i of
        Just c | c >= 48 && c <= 57 -> go (i + 1) (acc * 10 + (c - 48)) true
        _ -> if anyDigit then Just { val: acc, next: i } else Nothing
