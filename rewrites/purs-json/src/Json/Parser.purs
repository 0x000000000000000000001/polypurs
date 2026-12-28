module Json.Parser
  ( parse
  , parseWith
  , parseStringDirect
  , parseStringDirectWith
  , skipWsCodePoints
  , scanPlainCodePointsEnd
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (fromEnum)
import Data.Maybe (Maybe(..))
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Json.Number (NumberResult(..), parseNumberBytes, parseNumberString)
import Json.Types (ErrorKind(..), Json(..), JsonError(..), ParseConfig, defaultParseConfig)
import Json.Utf8 (codePointFromInt, combineSurrogates, hexNibble, isHighSurrogate, isLowSurrogate, isSurrogate)
import Partial.Unsafe (unsafePartial)

data ContainerFrame r
  = FArray (STArray r Json)
  | FObject (STArray r (Tuple String Json)) (STRef.STRef r String)

data StrRes
  = StrResOk String Int
  | StrResErr JsonError

unsafeCpAt :: Array CodePoint -> Int -> Int
unsafeCpAt arr idx = fromEnum (unsafePartial (Array.unsafeIndex arr idx))

-- | Check whether all code points in the array are 7-bit ASCII (< 0x80).
-- | When true, CodeUnits.slice is O(len) across all 6 backends (including purust & pypurs).
isAllAsciiCps :: Array CodePoint -> Int -> Int -> Boolean
isAllAsciiCps cps len i
  | i >= len = true
  | unsafeCpAt cps i >= 0x80 = false
  | otherwise = isAllAsciiCps cps len (i + 1)

-- | Parse a strict RFC 8259 JSON string with default configuration.
-- |
-- | Architecture note:
-- | Decodes `CodePoints.toCodePointArray` once in guaranteed O(N) time across all 6
-- | backends (avoiding O(N^2) UTF-16 rescanning in `purust` and `pypurs` `CodeUnits.charAt`
-- | on non-ASCII / non-BMP inputs). When the input is pure ASCII, escape-free strings
-- | use direct zero-allocation `CodeUnits.slice`; on Unicode inputs, escape-free strings
-- | slice the pre-decoded `Array CodePoint` in O(len).
parse :: String -> Either JsonError Json
parse = parseWith defaultParseConfig

skipWsCodePoints :: Array CodePoint -> Int -> Int -> Int
skipWsCodePoints cps len pos
  | pos >= len = pos
  | otherwise =
      let c = unsafeCpAt cps pos
      in if c == 0x20 || c == 0x0A || c == 0x0D || c == 0x09 then
           skipWsCodePoints cps len (pos + 1)
         else pos

-- | Scan until closing `"` (returns index >= 0), EOF (returns -1), or
-- | escape / control char / lone surrogate (returns -(idx + 2)).
scanPlainCodePointsEnd :: Array CodePoint -> Int -> Int -> Int
scanPlainCodePointsEnd cps len pos
  | pos >= len = -1
  | otherwise =
      let c = unsafeCpAt cps pos
      in if c == 0x22 then
           pos
         else if c < 0x20 || c == 0x5C || isSurrogate c then
           negate (pos + 2)
         else
           scanPlainCodePointsEnd cps len (pos + 1)

parseHex4Cps :: Array CodePoint -> Int -> Int -> Int
parseHex4Cps cps len pos
  | pos + 4 > len = -1
  | otherwise =
      let
        h0 = hexNibble (unsafeCpAt cps pos)
        h1 = hexNibble (unsafeCpAt cps (pos + 1))
        h2 = hexNibble (unsafeCpAt cps (pos + 2))
        h3 = hexNibble (unsafeCpAt cps (pos + 3))
      in if h0 < 0 || h1 < 0 || h2 < 0 || h3 < 0 then -1
         else (h0 * 4096) + (h1 * 256) + (h2 * 16) + h3

decodeStringCps :: String -> Boolean -> Array CodePoint -> Int -> Int -> StrRes
decodeStringCps rawStr allAscii cps len quotePos =
  let
    start = quotePos + 1
    fast = scanPlainCodePointsEnd cps len start
  in if fast >= 0 then
       let s =
             if start == fast then ""
             else if allAscii then CodeUnits.slice start fast rawStr
             else CodePoints.fromCodePointArray (Array.slice start fast cps)
       in StrResOk s (fast + 1)
     else if fast == -1 then
       StrResErr (JsonError { offset: len, kind: UnexpectedEof })
     else
       decodeStringCpsSlow cps len start ((negate fast) - 2)

decodeStringCpsSlow :: Array CodePoint -> Int -> Int -> Int -> StrRes
decodeStringCpsSlow cps len start slowStart = ST.run do
  out <- STArray.new
  preRef <- STRef.new start
  ST.while
    (map (\i -> i < slowStart) (STRef.read preRef))
    ( do
        i <- STRef.read preRef
        void (STArray.push (unsafePartial (Array.unsafeIndex cps i)) out)
        void (STRef.write (i + 1) preRef)
    )
  posRef <- STRef.new slowStart
  doneRef <- STRef.new false
  errRef <- STRef.new (Nothing :: Maybe JsonError)
  ST.while
    ( do
        d <- STRef.read doneRef
        e <- STRef.read errRef
        pure (not d && e == Nothing)
    )
    ( do
        p <- STRef.read posRef
        if p >= len then
          void (STRef.write (Just (JsonError { offset: len, kind: UnexpectedEof })) errRef)
        else do
          let c = unsafeCpAt cps p
          if c == 0x22 then do
            void (STRef.write (p + 1) posRef)
            void (STRef.write true doneRef)
          else if c < 0x20 then
            void (STRef.write (Just (JsonError { offset: p, kind: UnescapedControlChar c })) errRef)
          else if isSurrogate c then
            void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
          else if c == 0x5C then do
            let p1 = p + 1
            if p1 >= len then
              void (STRef.write (Just (JsonError { offset: len, kind: UnexpectedEof })) errRef)
            else do
              let esc = unsafeCpAt cps p1
              case esc of
                0x22 -> pushCp out posRef 0x22 (p1 + 1)
                0x5C -> pushCp out posRef 0x5C (p1 + 1)
                0x2F -> pushCp out posRef 0x2F (p1 + 1)
                0x62 -> pushCp out posRef 0x08 (p1 + 1)
                0x66 -> pushCp out posRef 0x0C (p1 + 1)
                0x6E -> pushCp out posRef 0x0A (p1 + 1)
                0x72 -> pushCp out posRef 0x0D (p1 + 1)
                0x74 -> pushCp out posRef 0x09 (p1 + 1)
                0x75 -> do
                  let hexPos = p1 + 1
                  let u1 = parseHex4Cps cps len hexPos
                  if u1 < 0 then
                    void (STRef.write (Just (JsonError { offset: hexPos, kind: InvalidUnicodeEscape })) errRef)
                  else if isHighSurrogate u1 then do
                    let nextEsc = hexPos + 4
                    if nextEsc + 6 <= len then
                      if unsafeCpAt cps nextEsc == 0x5C && unsafeCpAt cps (nextEsc + 1) == 0x75 then do
                        let u2 = parseHex4Cps cps len (nextEsc + 2)
                        if u2 < 0 then
                          void (STRef.write (Just (JsonError { offset: nextEsc + 2, kind: InvalidUnicodeEscape })) errRef)
                        else if isLowSurrogate u2 then
                          pushCp out posRef (combineSurrogates u1 u2) (nextEsc + 6)
                        else
                          void (STRef.write (Just (JsonError { offset: nextEsc, kind: LoneSurrogate })) errRef)
                      else
                        void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
                    else
                      void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
                  else if isLowSurrogate u1 then
                    void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
                  else
                    pushCp out posRef u1 (hexPos + 4)
                _ ->
                  void (STRef.write (Just (JsonError { offset: p1, kind: InvalidEscape })) errRef)
          else do
            void (STArray.push (unsafePartial (Array.unsafeIndex cps p)) out)
            void (STRef.write (p + 1) posRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (StrResErr e)
    Nothing -> do
      endPos <- STRef.read posRef
      frozen <- STArray.unsafeFreeze out
      pure (StrResOk (CodePoints.fromCodePointArray frozen) endPos)
  where
  pushCp :: forall r. STArray r CodePoint -> STRef.STRef r Int -> Int -> Int -> ST.ST r Unit
  pushCp arr pRef cp nextPos = do
    void (STArray.push (codePointFromInt cp) arr)
    void (STRef.write nextPos pRef)

-- | Extract ASCII number slice from CodePoint array into Int array for parseNumberBytes.
-- | Always reads from the pre-decoded `cps` array (O(digits)) rather than calling
-- | `CodeUnits.charAt` on `rawStr`, avoiding purust-strings' O(index) `bytes[..=idx].is_ascii()`
-- | rescan on multi-megabyte float-dense corpora such as canada.json.
parseNumberFromCps :: String -> Boolean -> Array CodePoint -> Int -> Int -> NumberResult
parseNumberFromCps _rawStr _allAscii cps len start =
  let
    end = scanNumberEndCps cps len start
    slice = buildIntSlice cps start end
  in case parseNumberBytes slice (end - start) 0 of
       NumOk v consumed -> NumOk v (start + consumed)
       NumErr (JsonError e) -> NumErr (JsonError { offset: start + e.offset, kind: e.kind })

scanNumberEndCps :: Array CodePoint -> Int -> Int -> Int
scanNumberEndCps cps len pos
  | pos >= len = pos
  | otherwise =
      let c = unsafeCpAt cps pos
      in if (c >= 0x30 && c <= 0x39)
           || c == 0x2D
           || c == 0x2B
           || c == 0x2E
           || c == 0x65
           || c == 0x45 then
           scanNumberEndCps cps len (pos + 1)
         else pos

buildIntSlice :: Array CodePoint -> Int -> Int -> Array Int
buildIntSlice cps start end = ST.run do
  arr <- STArray.new
  ref <- STRef.new start
  ST.while
    (map (\i -> i < end) (STRef.read ref))
    ( do
        i <- STRef.read ref
        void (STArray.push (unsafeCpAt cps i) arr)
        void (STRef.write (i + 1) ref)
    )
  STArray.unsafeFreeze arr

matchTrueCps :: Array CodePoint -> Int -> Int -> Boolean
matchTrueCps cps len pos =
  if pos + 4 <= len then
    unsafeCpAt cps (pos + 1) == 0x72
      && unsafeCpAt cps (pos + 2) == 0x75
      && unsafeCpAt cps (pos + 3) == 0x65
  else false

matchFalseCps :: Array CodePoint -> Int -> Int -> Boolean
matchFalseCps cps len pos =
  if pos + 5 <= len then
    unsafeCpAt cps (pos + 1) == 0x61
      && unsafeCpAt cps (pos + 2) == 0x6C
      && unsafeCpAt cps (pos + 3) == 0x73
      && unsafeCpAt cps (pos + 4) == 0x65
  else false

matchNullCps :: Array CodePoint -> Int -> Int -> Boolean
matchNullCps cps len pos =
  if pos + 4 <= len then
    unsafeCpAt cps (pos + 1) == 0x75
      && unsafeCpAt cps (pos + 2) == 0x6C
      && unsafeCpAt cps (pos + 3) == 0x6C
  else false

parseWith :: ParseConfig -> String -> Either JsonError Json
parseWith cfg rawStr = parseCodePointsWith cfg rawStr (CodePoints.toCodePointArray rawStr)

parseCodePointsWith :: ParseConfig -> String -> Array CodePoint -> Either JsonError Json
parseCodePointsWith cfg rawStr cps = ST.run do
  let len = Array.length cps
  let allAscii = isAllAsciiCps cps len 0
  let maxDepth = cfg.maxDepth
  posRef <- STRef.new (skipWsCodePoints cps len 0)
  phaseRef <- STRef.new 0
  valRef <- STRef.new JNull
  errRef <- STRef.new (Nothing :: Maybe JsonError)
  stack <- STArray.new
  depthRef <- STRef.new 0

  ST.while
    ( do
        ph <- STRef.read phaseRef
        e <- STRef.read errRef
        pure (ph /= 2 && e == Nothing)
    )
    ( do
        ph <- STRef.read phaseRef
        if ph == 0 then do
          p0 <- STRef.read posRef
          let p = skipWsCodePoints cps len p0
          if p >= len then
            void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
          else do
            let c = unsafeCpAt cps p
            if c == 0x22 then
              case decodeStringCps rawStr allAscii cps len p of
                StrResOk s nextPos -> do
                  void (STRef.write (JString s) valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                StrResErr e ->
                  void (STRef.write (Just e) errRef)
            else if c == 0x7B then do
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsCodePoints cps len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if unsafeCpAt cps p1 == 0x7D then do
                  void (STRef.write (JObject []) valRef)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else if unsafeCpAt cps p1 /= 0x22 then
                  void (STRef.write (Just (JsonError { offset: p1, kind: ExpectedKey })) errRef)
                else
                  case decodeStringCps rawStr allAscii cps len p1 of
                    StrResErr e ->
                      void (STRef.write (Just e) errRef)
                    StrResOk key afterKey -> do
                      let pColon = skipWsCodePoints cps len afterKey
                      if pColon >= len then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                      else if unsafeCpAt cps pColon /= 0x3A then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                      else do
                        pairs <- STArray.new
                        keyRef <- STRef.new key
                        void (STArray.push (FObject pairs keyRef) stack)
                        void (STRef.write (d + 1) depthRef)
                        void (STRef.write (pColon + 1) posRef)
            else if c == 0x5B then do
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsCodePoints cps len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if unsafeCpAt cps p1 == 0x5D then do
                  void (STRef.write (JArray []) valRef)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else do
                  elems <- STArray.new
                  void (STArray.push (FArray elems) stack)
                  void (STRef.write (d + 1) depthRef)
                  void (STRef.write p1 posRef)
            else if c == 0x74 then
              if matchTrueCps cps len p then do
                void (STRef.write (JBool true) valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if c == 0x66 then
              if matchFalseCps cps len p then do
                void (STRef.write (JBool false) valRef)
                void (STRef.write (p + 5) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if c == 0x6E then
              if matchNullCps cps len p then do
                void (STRef.write JNull valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if c == 0x2D || (c >= 0x30 && c <= 0x39) then
              case parseNumberFromCps rawStr allAscii cps len p of
                NumOk numVal nextPos -> do
                  void (STRef.write numVal valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumErr e ->
                  void (STRef.write (Just e) errRef)
            else
              void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedChar c })) errRef)
        else do
          d <- STRef.read depthRef
          if d == 0 then do
            p0 <- STRef.read posRef
            let pEnd = skipWsCodePoints cps len p0
            if pEnd == len then
              void (STRef.write 2 phaseRef)
            else
              void (STRef.write (Just (JsonError { offset: pEnd, kind: TrailingGarbage })) errRef)
          else do
            mTop <- STArray.peek (d - 1) stack
            val <- STRef.read valRef
            p0 <- STRef.read posRef
            let p = skipWsCodePoints cps len p0
            case mTop of
              Nothing ->
                void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
              Just (FArray elems) -> do
                void (STArray.push val elems)
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = unsafeCpAt cps p
                  if sep == 0x2C then do
                    void (STRef.write (p + 1) posRef)
                    void (STRef.write 0 phaseRef)
                  else if sep == 0x5D then do
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    frozen <- STArray.unsafeFreeze elems
                    void (STRef.write (JArray frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
              Just (FObject pairs keyRef) -> do
                k <- STRef.read keyRef
                void (STArray.push (Tuple k val) pairs)
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = unsafeCpAt cps p
                  if sep == 0x2C then do
                    let pKey = skipWsCodePoints cps len (p + 1)
                    if pKey >= len then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: UnexpectedEof })) errRef)
                    else if unsafeCpAt cps pKey /= 0x22 then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: ExpectedKey })) errRef)
                    else
                      case decodeStringCps rawStr allAscii cps len pKey of
                        StrResErr e ->
                          void (STRef.write (Just e) errRef)
                        StrResOk nextKey afterKey -> do
                          let pColon = skipWsCodePoints cps len afterKey
                          if pColon >= len then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                          else if unsafeCpAt cps pColon /= 0x3A then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                          else do
                            void (STRef.write nextKey keyRef)
                            void (STRef.write (pColon + 1) posRef)
                            void (STRef.write 0 phaseRef)
                  else if sep == 0x7D then do
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    frozen <- STArray.unsafeFreeze pairs
                    void (STRef.write (JObject frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> Right <$> STRef.read valRef

-- ============================================================================
-- Direct CodeUnits.charAt + CodeUnits.slice scanner (zero upfront array copy)
-- ============================================================================
-- | Direct String scanner using `CodeUnits.charAt` and `CodeUnits.slice` without
-- | allocating an upfront `Array CodePoint`. Optimal on JS/V8 and ASCII inputs;
-- | see COMPILER_BOTTLENECKS.md for empirical analysis of CodeUnits.charAt on
-- | non-ASCII / non-BMP inputs across purust and pypurs.
parseStringDirect :: String -> Either JsonError Json
parseStringDirect = parseStringDirectWith defaultParseConfig

cuAt :: String -> Int -> Int
cuAt s idx = case CodeUnits.charAt idx s of
  Just c -> fromEnum c
  Nothing -> -1

skipWsCu :: String -> Int -> Int -> Int
skipWsCu str len pos
  | pos >= len = pos
  | otherwise =
      let c = cuAt str pos
      in if c == 0x20 || c == 0x0A || c == 0x0D || c == 0x09 then
           skipWsCu str len (pos + 1)
         else pos

scanPlainCuEnd :: String -> Int -> Int -> Int
scanPlainCuEnd str len pos
  | pos >= len = -1
  | otherwise =
      let c = cuAt str pos
      in if c == 0x22 then
           pos
         else if c < 0x20 || c == 0x5C || c >= 0x80 then
           negate (pos + 2)
         else
           scanPlainCuEnd str len (pos + 1)

parseHex4Cu :: String -> Int -> Int -> Int
parseHex4Cu str len pos
  | pos + 4 > len = -1
  | otherwise =
      let
        h0 = hexNibble (cuAt str pos)
        h1 = hexNibble (cuAt str (pos + 1))
        h2 = hexNibble (cuAt str (pos + 2))
        h3 = hexNibble (cuAt str (pos + 3))
      in if h0 < 0 || h1 < 0 || h2 < 0 || h3 < 0 then -1
         else (h0 * 4096) + (h1 * 256) + (h2 * 16) + h3

decodeStringCu :: String -> Int -> Int -> StrRes
decodeStringCu str len quotePos =
  let
    start = quotePos + 1
    fast = scanPlainCuEnd str len start
  in if fast >= 0 then
       StrResOk (CodeUnits.slice start fast str) (fast + 1)
     else if fast == -1 then
       StrResErr (JsonError { offset: len, kind: UnexpectedEof })
     else
       decodeStringCuSlow str len start ((negate fast) - 2)

decodeStringCuSlow :: String -> Int -> Int -> Int -> StrRes
decodeStringCuSlow str len start slowStart = ST.run do
  out <- STArray.new
  preRef <- STRef.new start
  ST.while
    (map (\i -> i < slowStart) (STRef.read preRef))
    ( do
        i <- STRef.read preRef
        void (STArray.push (codePointFromInt (cuAt str i)) out)
        void (STRef.write (i + 1) preRef)
    )
  posRef <- STRef.new slowStart
  doneRef <- STRef.new false
  errRef <- STRef.new (Nothing :: Maybe JsonError)
  ST.while
    ( do
        d <- STRef.read doneRef
        e <- STRef.read errRef
        pure (not d && e == Nothing)
    )
    ( do
        p <- STRef.read posRef
        if p >= len then
          void (STRef.write (Just (JsonError { offset: len, kind: UnexpectedEof })) errRef)
        else do
          let c = cuAt str p
          if c == 0x22 then do
            void (STRef.write (p + 1) posRef)
            void (STRef.write true doneRef)
          else if c < 0x20 then
            void (STRef.write (Just (JsonError { offset: p, kind: UnescapedControlChar c })) errRef)
          else if isHighSurrogate c then do
            if p + 1 < len then do
              let c2 = cuAt str (p + 1)
              if isLowSurrogate c2 then do
                void (STArray.push (codePointFromInt (combineSurrogates c c2)) out)
                void (STRef.write (p + 2) posRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
            else
              void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
          else if isLowSurrogate c then
            void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
          else if c == 0x5C then do
            let p1 = p + 1
            if p1 >= len then
              void (STRef.write (Just (JsonError { offset: len, kind: UnexpectedEof })) errRef)
            else do
              let esc = cuAt str p1
              case esc of
                0x22 -> pushCp out posRef 0x22 (p1 + 1)
                0x5C -> pushCp out posRef 0x5C (p1 + 1)
                0x2F -> pushCp out posRef 0x2F (p1 + 1)
                0x62 -> pushCp out posRef 0x08 (p1 + 1)
                0x66 -> pushCp out posRef 0x0C (p1 + 1)
                0x6E -> pushCp out posRef 0x0A (p1 + 1)
                0x72 -> pushCp out posRef 0x0D (p1 + 1)
                0x74 -> pushCp out posRef 0x09 (p1 + 1)
                0x75 -> do
                  let hexPos = p1 + 1
                  let u1 = parseHex4Cu str len hexPos
                  if u1 < 0 then
                    void (STRef.write (Just (JsonError { offset: hexPos, kind: InvalidUnicodeEscape })) errRef)
                  else if isHighSurrogate u1 then do
                    let nextEsc = hexPos + 4
                    if nextEsc + 6 <= len then
                      if cuAt str nextEsc == 0x5C && cuAt str (nextEsc + 1) == 0x75 then do
                        let u2 = parseHex4Cu str len (nextEsc + 2)
                        if u2 < 0 then
                          void (STRef.write (Just (JsonError { offset: nextEsc + 2, kind: InvalidUnicodeEscape })) errRef)
                        else if isLowSurrogate u2 then
                          pushCp out posRef (combineSurrogates u1 u2) (nextEsc + 6)
                        else
                          void (STRef.write (Just (JsonError { offset: nextEsc, kind: LoneSurrogate })) errRef)
                      else
                        void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
                    else
                      void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
                  else if isLowSurrogate u1 then
                    void (STRef.write (Just (JsonError { offset: p, kind: LoneSurrogate })) errRef)
                  else
                    pushCp out posRef u1 (hexPos + 4)
                _ ->
                  void (STRef.write (Just (JsonError { offset: p1, kind: InvalidEscape })) errRef)
          else
            pushCp out posRef c (p + 1)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (StrResErr e)
    Nothing -> do
      endPos <- STRef.read posRef
      frozen <- STArray.unsafeFreeze out
      pure (StrResOk (CodePoints.fromCodePointArray frozen) endPos)
  where
  pushCp :: forall r. STArray r CodePoint -> STRef.STRef r Int -> Int -> Int -> ST.ST r Unit
  pushCp arr pRef cp nextPos = do
    void (STArray.push (codePointFromInt cp) arr)
    void (STRef.write nextPos pRef)

parseStringDirectWith :: ParseConfig -> String -> Either JsonError Json
parseStringDirectWith cfg str = ST.run do
  let len = CodeUnits.length str
  let maxDepth = cfg.maxDepth
  posRef <- STRef.new (skipWsCu str len 0)
  phaseRef <- STRef.new 0
  valRef <- STRef.new JNull
  errRef <- STRef.new (Nothing :: Maybe JsonError)
  stack <- STArray.new
  depthRef <- STRef.new 0

  ST.while
    ( do
        ph <- STRef.read phaseRef
        e <- STRef.read errRef
        pure (ph /= 2 && e == Nothing)
    )
    ( do
        ph <- STRef.read phaseRef
        if ph == 0 then do
          p0 <- STRef.read posRef
          let p = skipWsCu str len p0
          if p >= len then
            void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
          else do
            let c = cuAt str p
            if c == 0x22 then
              case decodeStringCu str len p of
                StrResOk s nextPos -> do
                  void (STRef.write (JString s) valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                StrResErr e ->
                  void (STRef.write (Just e) errRef)
            else if c == 0x7B then do
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsCu str len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if cuAt str p1 == 0x7D then do
                  void (STRef.write (JObject []) valRef)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else if cuAt str p1 /= 0x22 then
                  void (STRef.write (Just (JsonError { offset: p1, kind: ExpectedKey })) errRef)
                else
                  case decodeStringCu str len p1 of
                    StrResErr e ->
                      void (STRef.write (Just e) errRef)
                    StrResOk key afterKey -> do
                      let pColon = skipWsCu str len afterKey
                      if pColon >= len then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                      else if cuAt str pColon /= 0x3A then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                      else do
                        pairs <- STArray.new
                        keyRef <- STRef.new key
                        void (STArray.push (FObject pairs keyRef) stack)
                        void (STRef.write (d + 1) depthRef)
                        void (STRef.write (pColon + 1) posRef)
            else if c == 0x5B then do
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsCu str len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if cuAt str p1 == 0x5D then do
                  void (STRef.write (JArray []) valRef)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else do
                  elems <- STArray.new
                  void (STArray.push (FArray elems) stack)
                  void (STRef.write (d + 1) depthRef)
                  void (STRef.write p1 posRef)
            else if c == 0x74 then
              if p + 4 <= len && CodeUnits.slice p (p + 4) str == "true" then do
                void (STRef.write (JBool true) valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if c == 0x66 then
              if p + 5 <= len && CodeUnits.slice p (p + 5) str == "false" then do
                void (STRef.write (JBool false) valRef)
                void (STRef.write (p + 5) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if c == 0x6E then
              if p + 4 <= len && CodeUnits.slice p (p + 4) str == "null" then do
                void (STRef.write JNull valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if c == 0x2D || (c >= 0x30 && c <= 0x39) then
              case parseNumberString str len p of
                NumOk numVal nextPos -> do
                  void (STRef.write numVal valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumErr e ->
                  void (STRef.write (Just e) errRef)
            else
              void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedChar c })) errRef)
        else do
          d <- STRef.read depthRef
          if d == 0 then do
            p0 <- STRef.read posRef
            let pEnd = skipWsCu str len p0
            if pEnd == len then
              void (STRef.write 2 phaseRef)
            else
              void (STRef.write (Just (JsonError { offset: pEnd, kind: TrailingGarbage })) errRef)
          else do
            mTop <- STArray.peek (d - 1) stack
            val <- STRef.read valRef
            p0 <- STRef.read posRef
            let p = skipWsCu str len p0
            case mTop of
              Nothing ->
                void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
              Just (FArray elems) -> do
                void (STArray.push val elems)
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = cuAt str p
                  if sep == 0x2C then do
                    void (STRef.write (p + 1) posRef)
                    void (STRef.write 0 phaseRef)
                  else if sep == 0x5D then do
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    frozen <- STArray.unsafeFreeze elems
                    void (STRef.write (JArray frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
              Just (FObject pairs keyRef) -> do
                k <- STRef.read keyRef
                void (STArray.push (Tuple k val) pairs)
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = cuAt str p
                  if sep == 0x2C then do
                    let pKey = skipWsCu str len (p + 1)
                    if pKey >= len then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: UnexpectedEof })) errRef)
                    else if cuAt str pKey /= 0x22 then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: ExpectedKey })) errRef)
                    else
                      case decodeStringCu str len pKey of
                        StrResErr e ->
                          void (STRef.write (Just e) errRef)
                        StrResOk nextKey afterKey -> do
                          let pColon = skipWsCu str len afterKey
                          if pColon >= len then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                          else if cuAt str pColon /= 0x3A then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                          else do
                            void (STRef.write nextKey keyRef)
                            void (STRef.write (pColon + 1) posRef)
                            void (STRef.write 0 phaseRef)
                  else if sep == 0x7D then do
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    frozen <- STArray.unsafeFreeze pairs
                    void (STRef.write (JObject frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> Right <$> STRef.read valRef
