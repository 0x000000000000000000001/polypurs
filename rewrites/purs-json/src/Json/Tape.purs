module Json.Tape
  ( Tape(..)
  , TapeEntry(..)
  , TapeStats
  , StructuralIndex
  , SaxEvent(..)
  , scanStructuralIndex
  , indexBytes
  , indexBytesWith
  , indexString
  , indexStringWith
  , skipTapeValue
  , tapeStats
  , tapeToJson
  , foldSax
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Json.BytesParser (StringResult(..), decodeStringBytes, scanPlainAsciiEnd, skipWsBytes)
import Json.Number (NumberResult(..), parseNumberBytes)
import Json.Types (ErrorKind(..), Json(..), JsonError(..), ParseConfig, defaultParseConfig)
import Json.Utf8 (Utf8Decode(..), decodeUtf8At, hexNibble, isHighSurrogate, isLowSurrogate, stringToUtf8, unsafeByteAt)
import Partial.Unsafe (unsafePartial)

-- | Flat simdjson-style tape entry.
-- | Container open/close entries store matching tape indices so any subtree can
-- | be skipped in O(1) without traversing its contents.
-- | Strings and big integers store zero-copy byte spans into the source buffer.
data TapeEntry
  = TStartObject Int
  | TEndObject Int
  | TStartArray Int
  | TEndArray Int
  | TKey Int Int Boolean
  | TString Int Int Boolean
  | TInt Int
  | TBigInt Int Int
  | TNumber Number
  | TBool Boolean
  | TNull

derive instance eqTapeEntry :: Eq TapeEntry

instance showTapeEntry :: Show TapeEntry where
  show (TStartObject j) = "TStartObject(" <> show j <> ")"
  show (TEndObject j) = "TEndObject(" <> show j <> ")"
  show (TStartArray j) = "TStartArray(" <> show j <> ")"
  show (TEndArray j) = "TEndArray(" <> show j <> ")"
  show (TKey s e esc) = "TKey(" <> show s <> "," <> show e <> "," <> show esc <> ")"
  show (TString s e esc) = "TString(" <> show s <> "," <> show e <> "," <> show esc <> ")"
  show (TInt n) = "TInt(" <> show n <> ")"
  show (TBigInt s e) = "TBigInt(" <> show s <> "," <> show e <> ")"
  show (TNumber n) = "TNumber(" <> show n <> ")"
  show (TBool b) = "TBool(" <> show b <> ")"
  show TNull = "TNull"

-- | Indexed JSON document: original UTF-8 byte buffer + flat jump-linked tape.
newtype Tape = Tape
  { source :: Array Int
  , entries :: Array TapeEntry
  }

type TapeStats =
  { entryCount :: Int
  , objects :: Int
  , arrays :: Int
  , keys :: Int
  , strings :: Int
  , escapedStrings :: Int
  , ints :: Int
  , bigInts :: Int
  , numbers :: Int
  , bools :: Int
  , nulls :: Int
  , maxDepth :: Int
  }

-- | Stage-1 structural byte offset index (simdjson Stage 1 style).
type StructuralIndex =
  { offsets :: Array Int
  , stringQuotes :: Int
  , maxOpenDepth :: Int
  }

-- | Streaming SAX event emitted by `foldSax`.
data SaxEvent
  = SaxStartObject
  | SaxEndObject
  | SaxStartArray
  | SaxEndArray
  | SaxKey String
  | SaxString String
  | SaxInt Int
  | SaxBigInt String
  | SaxNumber Number
  | SaxBool Boolean
  | SaxNull

derive instance eqSaxEvent :: Eq SaxEvent

-- | Stage-1 structural scanner: locates all JSON structural character byte
-- | offsets outside strings (`{`, `}`, `[`, `]`, `:`, `,`) in a single linear pass,
-- | while strictly validating string control chars/escapes/UTF-8 and bracket balance.
scanStructuralIndex :: Array Int -> Either JsonError StructuralIndex
scanStructuralIndex bytes = ST.run do
  let len = Array.length bytes
  offs <- STArray.new
  openStack <- STArray.new
  posRef <- STRef.new 0
  inStrRef <- STRef.new false
  escRef <- STRef.new false
  quotesRef <- STRef.new 0
  depthRef <- STRef.new 0
  maxDepthRef <- STRef.new 0
  errRef <- STRef.new (Nothing :: Maybe JsonError)
  ST.while
    ( do
        p <- STRef.read posRef
        e <- STRef.read errRef
        pure (p < len && e == Nothing)
    )
    ( do
        p <- STRef.read posRef
        let b = unsafeByteAt bytes p
        if b < 0 || b > 0xFF then
          void (STRef.write (Just (JsonError { offset: p, kind: InvalidUtf8 })) errRef)
        else do
          inStr <- STRef.read inStrRef
          if inStr then do
            esc <- STRef.read escRef
            if esc then
              if b < 0x20 then
                void (STRef.write (Just (JsonError { offset: p, kind: UnescapedControlChar b })) errRef)
              else if b == 0x22 || b == 0x5C || b == 0x2F || b == 0x62 || b == 0x66 || b == 0x6E || b == 0x72 || b == 0x74 || b == 0x75 then do
                void (STRef.write false escRef)
                void (STRef.write (p + 1) posRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidEscape })) errRef)
            else if b == 0x5C then do
              void (STRef.write true escRef)
              void (STRef.write (p + 1) posRef)
            else if b == 0x22 then do
              void (STRef.write false inStrRef)
              void (STRef.write (p + 1) posRef)
            else if b < 0x20 then
              void (STRef.write (Just (JsonError { offset: p, kind: UnescapedControlChar b })) errRef)
            else if b < 0x80 then
              void (STRef.write (p + 1) posRef)
            else
              case decodeUtf8At bytes len p of
                Utf8Ok _ nextPos -> void (STRef.write nextPos posRef)
                Utf8Err errPos -> void (STRef.write (Just (JsonError { offset: errPos, kind: InvalidUtf8 })) errRef)
          else do
            if b == 0x22 then do
              void (STRef.write true inStrRef)
              void (STRef.modify (_ + 1) quotesRef)
              void (STRef.write (p + 1) posRef)
            else if b == 0x7B then do
              void (STArray.push p offs)
              void (STArray.push 0x7D openStack)
              dPrev <- STRef.read depthRef
              let d = dPrev + 1
              void (STRef.write d depthRef)
              md <- STRef.read maxDepthRef
              when (d > md) (void (STRef.write d maxDepthRef))
              void (STRef.write (p + 1) posRef)
            else if b == 0x5B then do
              void (STArray.push p offs)
              void (STArray.push 0x5D openStack)
              dPrev <- STRef.read depthRef
              let d = dPrev + 1
              void (STRef.write d depthRef)
              md <- STRef.read maxDepthRef
              when (d > md) (void (STRef.write d maxDepthRef))
              void (STRef.write (p + 1) posRef)
            else if b == 0x7D || b == 0x5D then do
              mExpected <- STArray.pop openStack
              case mExpected of
                Just expected | expected == b -> do
                  void (STArray.push p offs)
                  dPrev <- STRef.read depthRef
                  void (STRef.write (dPrev - 1) depthRef)
                  void (STRef.write (p + 1) posRef)
                _ ->
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedByte b })) errRef)
            else if b == 0x3A then do
              d <- STRef.read depthRef
              if d <= 0 then
                void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedByte b })) errRef)
              else do
                mTop <- STArray.peek (d - 1) openStack
                case mTop of
                  Just 0x7D -> do
                    void (STArray.push p offs)
                    void (STRef.write (p + 1) posRef)
                  _ ->
                    void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedByte b })) errRef)
            else if b == 0x2C then do
              d <- STRef.read depthRef
              if d <= 0 then
                void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedByte b })) errRef)
              else do
                void (STArray.push p offs)
                void (STRef.write (p + 1) posRef)
            else if b >= 0x80 then
              void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedByte b })) errRef)
            else
              void (STRef.write (p + 1) posRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> do
      inStr <- STRef.read inStrRef
      if inStr then
        pure (Left (JsonError { offset: len, kind: UnexpectedEof }))
      else do
        d <- STRef.read depthRef
        if d /= 0 then
          pure (Left (JsonError { offset: len, kind: UnexpectedEof }))
        else do
          frozen <- STArray.unsafeFreeze offs
          q <- STRef.read quotesRef
          md <- STRef.read maxDepthRef
          pure (Right { offsets: frozen, stringQuotes: q, maxOpenDepth: md })

-- | Zero-copy string validation result (does not allocate a decoded String).
data SpanResult
  = SpanOk Int Boolean
  | SpanErr JsonError

parseHex4Bytes :: Array Int -> Int -> Int -> Int
parseHex4Bytes bytes len pos
  | pos + 4 > len = -1
  | otherwise =
      let
        h0 = hexNibble (unsafeByteAt bytes pos)
        h1 = hexNibble (unsafeByteAt bytes (pos + 1))
        h2 = hexNibble (unsafeByteAt bytes (pos + 2))
        h3 = hexNibble (unsafeByteAt bytes (pos + 3))
      in if h0 < 0 || h1 < 0 || h2 < 0 || h3 < 0 then -1
         else (h0 * 4096) + (h1 * 256) + (h2 * 16) + h3

-- | Validate an RFC 8259 string in-place without allocating a decoded String.
validateStringSpan :: Array Int -> Int -> Int -> SpanResult
validateStringSpan bytes len quotePos =
  let
    start = quotePos + 1
    fast = scanPlainAsciiEnd bytes len start
  in if fast >= 0 then
       SpanOk fast false
     else if fast == -1 then
       SpanErr (JsonError { offset: len, kind: UnexpectedEof })
     else
       validateStringSpanSlow bytes len ((negate fast) - 2) false

validateStringSpanSlow :: Array Int -> Int -> Int -> Boolean -> SpanResult
validateStringSpanSlow bytes len pos hasEsc
  | pos >= len = SpanErr (JsonError { offset: len, kind: UnexpectedEof })
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b < 0 || b > 0xFF then
           SpanErr (JsonError { offset: pos, kind: InvalidUtf8 })
         else if b == 0x22 then
           SpanOk pos hasEsc
         else if b < 0x20 then
           SpanErr (JsonError { offset: pos, kind: UnescapedControlChar b })
         else if b == 0x5C then
           let p1 = pos + 1
           in if p1 >= len then
                SpanErr (JsonError { offset: len, kind: UnexpectedEof })
              else
                let esc = unsafeByteAt bytes p1
                in if esc < 0 || esc > 0xFF then
                     SpanErr (JsonError { offset: p1, kind: InvalidUtf8 })
                   else case esc of
                  0x22 -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x5C -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x2F -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x62 -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x66 -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x6E -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x72 -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x74 -> validateStringSpanSlow bytes len (p1 + 1) true
                  0x75 ->
                    let
                      hexPos = p1 + 1
                      u1 = parseHex4Bytes bytes len hexPos
                    in if u1 < 0 then
                         SpanErr (JsonError { offset: hexPos, kind: InvalidUnicodeEscape })
                       else if isHighSurrogate u1 then
                         let nextEsc = hexPos + 4
                         in if nextEsc + 6 <= len then
                              if unsafeByteAt bytes nextEsc == 0x5C && unsafeByteAt bytes (nextEsc + 1) == 0x75 then
                                let u2 = parseHex4Bytes bytes len (nextEsc + 2)
                                in if u2 < 0 then
                                     SpanErr (JsonError { offset: nextEsc + 2, kind: InvalidUnicodeEscape })
                                   else if isLowSurrogate u2 then
                                     validateStringSpanSlow bytes len (nextEsc + 6) true
                                   else
                                     SpanErr (JsonError { offset: nextEsc, kind: LoneSurrogate })
                              else
                                SpanErr (JsonError { offset: pos, kind: LoneSurrogate })
                            else
                              SpanErr (JsonError { offset: pos, kind: LoneSurrogate })
                       else if isLowSurrogate u1 then
                         SpanErr (JsonError { offset: pos, kind: LoneSurrogate })
                       else
                         validateStringSpanSlow bytes len (hexPos + 4) true
                  _ ->
                    SpanErr (JsonError { offset: p1, kind: InvalidEscape })
         else if b < 0x80 then
           validateStringSpanSlow bytes len (pos + 1) hasEsc
         else
           case decodeUtf8At bytes len pos of
             Utf8Ok _ nextPos -> validateStringSpanSlow bytes len nextPos hasEsc
             Utf8Err errPos -> SpanErr (JsonError { offset: errPos, kind: InvalidUtf8 })

-- | Container stack frame for Stage-2 tape construction.
-- | Stores (isObject, openTapeIndex).
data TapeFrame
  = TFArray Int
  | TFObject Int

matchTrue :: Array Int -> Int -> Int -> Boolean
matchTrue bytes len pos =
  if pos + 4 <= len then
    unsafeByteAt bytes (pos + 1) == 0x72
      && unsafeByteAt bytes (pos + 2) == 0x75
      && unsafeByteAt bytes (pos + 3) == 0x65
  else false

matchFalse :: Array Int -> Int -> Int -> Boolean
matchFalse bytes len pos =
  if pos + 5 <= len then
    unsafeByteAt bytes (pos + 1) == 0x61
      && unsafeByteAt bytes (pos + 2) == 0x6C
      && unsafeByteAt bytes (pos + 3) == 0x73
      && unsafeByteAt bytes (pos + 4) == 0x65
  else false

matchNull :: Array Int -> Int -> Int -> Boolean
matchNull bytes len pos =
  if pos + 4 <= len then
    unsafeByteAt bytes (pos + 1) == 0x75
      && unsafeByteAt bytes (pos + 2) == 0x6C
      && unsafeByteAt bytes (pos + 3) == 0x6C
  else false

-- | Build a flat jump-linked structural tape from raw UTF-8 bytes.
indexBytes :: Array Int -> Either JsonError Tape
indexBytes = indexBytesWith defaultParseConfig

indexBytesWith :: ParseConfig -> Array Int -> Either JsonError Tape
indexBytesWith cfg bytes = ST.run do
  let len = Array.length bytes
  let maxDepth = cfg.maxDepth
  tape <- STArray.new
  stack <- STArray.new
  posRef <- STRef.new (skipWsBytes bytes len 0)
  phaseRef <- STRef.new 0
  depthRef <- STRef.new 0
  errRef <- STRef.new (Nothing :: Maybe JsonError)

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
          let p = skipWsBytes bytes len p0
          if p >= len then
            void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
          else do
            let b = unsafeByteAt bytes p
            if b == 0x22 then
              case validateStringSpan bytes len p of
                SpanOk closePos hasEsc -> do
                  void (STArray.push (TString p closePos hasEsc) tape)
                  void (STRef.write (closePos + 1) posRef)
                  void (STRef.write 1 phaseRef)
                SpanErr e ->
                  void (STRef.write (Just e) errRef)
            else if b == 0x7B then do
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsBytes bytes len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if unsafeByteAt bytes p1 == 0x7D then do
                  openIdx <- STArray.length tape
                  void (STArray.push (TStartObject (openIdx + 1)) tape)
                  void (STArray.push (TEndObject openIdx) tape)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else if unsafeByteAt bytes p1 /= 0x22 then
                  void (STRef.write (Just (JsonError { offset: p1, kind: ExpectedKey })) errRef)
                else
                  case validateStringSpan bytes len p1 of
                    SpanErr e ->
                      void (STRef.write (Just e) errRef)
                    SpanOk keyEnd keyEsc -> do
                      let pColon = skipWsBytes bytes len (keyEnd + 1)
                      if pColon >= len then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                      else if unsafeByteAt bytes pColon /= 0x3A then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                      else do
                        openIdx <- STArray.length tape
                        void (STArray.push (TStartObject 0) tape)
                        void (STArray.push (TKey p1 keyEnd keyEsc) tape)
                        void (STArray.push (TFObject openIdx) stack)
                        void (STRef.write (d + 1) depthRef)
                        void (STRef.write (pColon + 1) posRef)
            else if b == 0x5B then do
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsBytes bytes len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if unsafeByteAt bytes p1 == 0x5D then do
                  openIdx <- STArray.length tape
                  void (STArray.push (TStartArray (openIdx + 1)) tape)
                  void (STArray.push (TEndArray openIdx) tape)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else do
                  openIdx <- STArray.length tape
                  void (STArray.push (TStartArray 0) tape)
                  void (STArray.push (TFArray openIdx) stack)
                  void (STRef.write (d + 1) depthRef)
                  void (STRef.write p1 posRef)
            else if b == 0x74 then
              if matchTrue bytes len p then do
                void (STArray.push (TBool true) tape)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if b == 0x66 then
              if matchFalse bytes len p then do
                void (STArray.push (TBool false) tape)
                void (STRef.write (p + 5) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if b == 0x6E then
              if matchNull bytes len p then do
                void (STArray.push TNull tape)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if b == 0x2D || (b >= 0x30 && b <= 0x39) then
              case parseNumberBytes bytes len p of
                NumOk (JInt n) nextPos -> do
                  void (STArray.push (TInt n) tape)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumOk (JBigInt _) nextPos -> do
                  void (STArray.push (TBigInt p nextPos) tape)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumOk (JNumber n) nextPos -> do
                  void (STArray.push (TNumber n) tape)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumOk _ nextPos -> do
                  void (STArray.push TNull tape)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumErr e ->
                  void (STRef.write (Just e) errRef)
            else
              void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedByte b })) errRef)
        else do
          d <- STRef.read depthRef
          if d == 0 then do
            p0 <- STRef.read posRef
            let pEnd = skipWsBytes bytes len p0
            if pEnd == len then
              void (STRef.write 2 phaseRef)
            else
              void (STRef.write (Just (JsonError { offset: pEnd, kind: TrailingGarbage })) errRef)
          else do
            mTop <- STArray.peek (d - 1) stack
            p0 <- STRef.read posRef
            let p = skipWsBytes bytes len p0
            case mTop of
              Nothing ->
                void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
              Just (TFArray openIdx) ->
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = unsafeByteAt bytes p
                  if sep == 0x2C then do
                    void (STRef.write (p + 1) posRef)
                    void (STRef.write 0 phaseRef)
                  else if sep == 0x5D then do
                    closeIdx <- STArray.length tape
                    void (STArray.push (TEndArray openIdx) tape)
                    void (STArray.poke openIdx (TStartArray closeIdx) tape)
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
              Just (TFObject openIdx) ->
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = unsafeByteAt bytes p
                  if sep == 0x2C then do
                    let pKey = skipWsBytes bytes len (p + 1)
                    if pKey >= len then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: UnexpectedEof })) errRef)
                    else if unsafeByteAt bytes pKey /= 0x22 then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: ExpectedKey })) errRef)
                    else
                      case validateStringSpan bytes len pKey of
                        SpanErr e ->
                          void (STRef.write (Just e) errRef)
                        SpanOk keyEnd keyEsc -> do
                          let pColon = skipWsBytes bytes len (keyEnd + 1)
                          if pColon >= len then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                          else if unsafeByteAt bytes pColon /= 0x3A then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                          else do
                            void (STArray.push (TKey pKey keyEnd keyEsc) tape)
                            void (STRef.write (pColon + 1) posRef)
                            void (STRef.write 0 phaseRef)
                  else if sep == 0x7D then do
                    closeIdx <- STArray.length tape
                    void (STArray.push (TEndObject openIdx) tape)
                    void (STArray.poke openIdx (TStartObject closeIdx) tape)
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> do
      frozen <- STArray.unsafeFreeze tape
      pure (Right (Tape { source: bytes, entries: frozen }))

indexString :: String -> Either JsonError Tape
indexString = indexStringWith defaultParseConfig

indexStringWith :: ParseConfig -> String -> Either JsonError Tape
indexStringWith cfg str = case stringToUtf8 str of
  Left idx -> Left (JsonError { offset: idx, kind: LoneSurrogate })
  Right bs -> indexBytesWith cfg bs

-- | O(1) subtree skip on a flat Tape: given the tape index of any value,
-- | returns the tape index immediately after that entire value (skipping whole
-- | objects or arrays in one jump).
skipTapeValue :: Array TapeEntry -> Int -> Int
skipTapeValue entries idx =
  case Array.index entries idx of
    Just (TStartObject endIdx) -> endIdx + 1
    Just (TStartArray endIdx) -> endIdx + 1
    Just _ -> idx + 1
    Nothing -> idx

-- | Compute summary statistics over an indexed Tape in a single linear scan.
tapeStats :: Tape -> TapeStats
tapeStats (Tape t) = ST.run do
  let es = t.entries
  let len = Array.length es
  objRef <- STRef.new 0
  arrRef <- STRef.new 0
  keyRef <- STRef.new 0
  strRef <- STRef.new 0
  escRef <- STRef.new 0
  intRef <- STRef.new 0
  bigRef <- STRef.new 0
  numRef <- STRef.new 0
  boolRef <- STRef.new 0
  nullRef <- STRef.new 0
  curDepthRef <- STRef.new 0
  maxDepthRef <- STRef.new 0
  idxRef <- STRef.new 0
  ST.while
    (map (\i -> i < len) (STRef.read idxRef))
    ( do
        i <- STRef.read idxRef
        case unsafePartial (Array.unsafeIndex es i) of
          TStartObject _ -> do
            void (STRef.modify (_ + 1) objRef)
            dPrev <- STRef.read curDepthRef
            let d = dPrev + 1
            void (STRef.write d curDepthRef)
            md <- STRef.read maxDepthRef
            when (d > md) (void (STRef.write d maxDepthRef))
          TEndObject _ ->
            void (STRef.modify (_ - 1) curDepthRef)
          TStartArray _ -> do
            void (STRef.modify (_ + 1) arrRef)
            dPrev <- STRef.read curDepthRef
            let d = dPrev + 1
            void (STRef.write d curDepthRef)
            md <- STRef.read maxDepthRef
            when (d > md) (void (STRef.write d maxDepthRef))
          TEndArray _ ->
            void (STRef.modify (_ - 1) curDepthRef)
          TKey _ _ esc -> do
            void (STRef.modify (_ + 1) keyRef)
            when esc (void (STRef.modify (_ + 1) escRef))
          TString _ _ esc -> do
            void (STRef.modify (_ + 1) strRef)
            when esc (void (STRef.modify (_ + 1) escRef))
          TInt _ -> void (STRef.modify (_ + 1) intRef)
          TBigInt _ _ -> void (STRef.modify (_ + 1) bigRef)
          TNumber _ -> void (STRef.modify (_ + 1) numRef)
          TBool _ -> void (STRef.modify (_ + 1) boolRef)
          TNull -> void (STRef.modify (_ + 1) nullRef)
        void (STRef.write (i + 1) idxRef)
    )
  objects <- STRef.read objRef
  arrays <- STRef.read arrRef
  keys <- STRef.read keyRef
  strings <- STRef.read strRef
  escapedStrings <- STRef.read escRef
  ints <- STRef.read intRef
  bigInts <- STRef.read bigRef
  numbers <- STRef.read numRef
  bools <- STRef.read boolRef
  nulls <- STRef.read nullRef
  maxDepth <- STRef.read maxDepthRef
  pure
    { entryCount: len
    , objects
    , arrays
    , keys
    , strings
    , escapedStrings
    , ints
    , bigInts
    , numbers
    , bools
    , nulls
    , maxDepth
    }

-- | Helper to materialize an ASCII BigInt span from the source bytes.
decodeBigIntSpan :: Array Int -> Int -> Int -> String
decodeBigIntSpan bytes start end =
  let len = Array.length bytes
  in if start < 0 || end > len || start >= end then ""
     else case decodeStringBytes (Array.snoc (Array.cons 0x22 (Array.slice start end bytes)) 0x22) (end - start + 2) 0 of
       StrOk s _ -> s
       StrErr _ -> ""

decodeTapeBigInt :: Array Int -> Int -> Int -> Int -> Either JsonError String
decodeTapeBigInt bytes entryIdx start end =
  let len = Array.length bytes
  in if start < 0 || end > len || start >= end then
       Left (JsonError { offset: entryIdx, kind: InvalidTape })
     else
       Right (decodeBigIntSpan bytes start end)

-- | Decode a validated lazy string span from the Tape source buffer.
decodeTapeString :: Array Int -> Int -> Int -> Either JsonError String
decodeTapeString bytes quotePos closePos =
  let len = Array.length bytes
  in if quotePos < 0 || closePos >= len || quotePos >= closePos then
       Left (JsonError { offset: quotePos, kind: InvalidTape })
     else if unsafeByteAt bytes quotePos /= 0x22 || unsafeByteAt bytes closePos /= 0x22 then
       Left (JsonError { offset: quotePos, kind: InvalidTape })
     else
       case decodeStringBytes bytes (closePos + 1) quotePos of
         StrOk s nextPos ->
           if nextPos == closePos + 1 then Right s
           else Left (JsonError { offset: quotePos, kind: InvalidTape })
         StrErr e -> Left e

data DomFrame r
  = DFArray (STArray r Json)
  | DFObject (STArray r (Tuple String Json)) (STRef.STRef r Boolean) (STRef.STRef r String)

-- | Materialize a flat Tape into a full Json DOM iteratively (zero native recursion).
-- | Strictly validates tape structure: single root, no trailing entries, balanced
-- | matching containers, and strict key/value alternation inside objects.
tapeToJson :: Tape -> Either JsonError Json
tapeToJson (Tape t) = ST.run do
  let bytes = t.source
  let es = t.entries
  let len = Array.length es
  if len == 0 then
    pure (Left (JsonError { offset: 0, kind: InvalidTape }))
  else do
    stack <- STArray.new
    depthRef <- STRef.new 0
    idxRef <- STRef.new 0
    rootRef <- STRef.new (Nothing :: Maybe Json)
    hasRootRef <- STRef.new false
    errRef <- STRef.new (Nothing :: Maybe JsonError)

    let
      canStartValue :: forall r. STArray r (DomFrame r) -> STRef.STRef r Int -> ST.ST r Boolean
      canStartValue stk dRef = do
        d <- STRef.read dRef
        if d == 0 then pure true
        else do
          mTop <- STArray.peek (d - 1) stk
          case mTop of
            Just (DFArray _) -> pure true
            Just (DFObject _ hasKeyRef _) -> STRef.read hasKeyRef
            Nothing -> pure false

      deliver
        :: forall r
         . STArray r (DomFrame r)
        -> STRef.STRef r Int
        -> STRef.STRef r (Maybe Json)
        -> STRef.STRef r Boolean
        -> STRef.STRef r (Maybe JsonError)
        -> Int
        -> Json
        -> ST.ST r Unit
      deliver stk dRef rRef hrRef eRef entryIdx v = do
        d <- STRef.read dRef
        if d == 0 then do
          hr <- STRef.read hrRef
          if hr then
            void (STRef.write (Just (JsonError { offset: entryIdx, kind: InvalidTape })) eRef)
          else do
            void (STRef.write (Just v) rRef)
            void (STRef.write true hrRef)
        else do
          mTop <- STArray.peek (d - 1) stk
          case mTop of
            Just (DFArray elems) -> void (STArray.push v elems)
            Just (DFObject pairs hasKeyRef kRef) -> do
              hasKey <- STRef.read hasKeyRef
              if not hasKey then
                void (STRef.write (Just (JsonError { offset: entryIdx, kind: InvalidTape })) eRef)
              else do
                k <- STRef.read kRef
                void (STArray.push (Tuple k v) pairs)
                void (STRef.write false hasKeyRef)
            Nothing ->
              void (STRef.write (Just (JsonError { offset: entryIdx, kind: InvalidTape })) eRef)

    ST.while
      ( do
          i <- STRef.read idxRef
          e <- STRef.read errRef
          pure (i < len && e == Nothing)
      )
      ( do
          i <- STRef.read idxRef
          hasRoot <- STRef.read hasRootRef
          if hasRoot then
            void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
          else do
            case unsafePartial (Array.unsafeIndex es i) of
              TStartObject _ -> do
                ok <- canStartValue stack depthRef
                if not ok then
                  void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
                else do
                  pairs <- STArray.new
                  hasKeyRef <- STRef.new false
                  kRef <- STRef.new ""
                  void (STArray.push (DFObject pairs hasKeyRef kRef) stack)
                  void (STRef.modify (_ + 1) depthRef)
              TEndObject _ -> do
                d <- STRef.read depthRef
                if d <= 0 then
                  void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
                else do
                  mPop <- STArray.pop stack
                  case mPop of
                    Just (DFObject pairs hasKeyRef _) -> do
                      hasKey <- STRef.read hasKeyRef
                      if hasKey then
                        void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
                      else do
                        void (STRef.write (d - 1) depthRef)
                        frozen <- STArray.unsafeFreeze pairs
                        deliver stack depthRef rootRef hasRootRef errRef i (JObject frozen)
                    _ ->
                      void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
              TStartArray _ -> do
                ok <- canStartValue stack depthRef
                if not ok then
                  void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
                else do
                  elems <- STArray.new
                  void (STArray.push (DFArray elems) stack)
                  void (STRef.modify (_ + 1) depthRef)
              TEndArray _ -> do
                d <- STRef.read depthRef
                if d <= 0 then
                  void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
                else do
                  mPop <- STArray.pop stack
                  case mPop of
                    Just (DFArray elems) -> do
                      void (STRef.write (d - 1) depthRef)
                      frozen <- STArray.unsafeFreeze elems
                      deliver stack depthRef rootRef hasRootRef errRef i (JArray frozen)
                    _ ->
                      void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
              TKey qp cp _ -> do
                d <- STRef.read depthRef
                if d <= 0 then
                  void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
                else do
                  mTop <- STArray.peek (d - 1) stack
                  case mTop of
                    Just (DFObject _ hasKeyRef kRef) -> do
                      hasKey <- STRef.read hasKeyRef
                      if hasKey then
                        void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
                      else
                        case decodeTapeString bytes qp cp of
                          Left e -> void (STRef.write (Just e) errRef)
                          Right k -> do
                            void (STRef.write k kRef)
                            void (STRef.write true hasKeyRef)
                    _ ->
                      void (STRef.write (Just (JsonError { offset: i, kind: InvalidTape })) errRef)
              TString qp cp _ ->
                case decodeTapeString bytes qp cp of
                  Left e -> void (STRef.write (Just e) errRef)
                  Right s -> deliver stack depthRef rootRef hasRootRef errRef i (JString s)
              TInt n -> deliver stack depthRef rootRef hasRootRef errRef i (JInt n)
              TBigInt s e ->
                case decodeTapeBigInt bytes i s e of
                  Left err -> void (STRef.write (Just err) errRef)
                  Right numStr -> deliver stack depthRef rootRef hasRootRef errRef i (JBigInt numStr)
              TNumber n -> deliver stack depthRef rootRef hasRootRef errRef i (JNumber n)
              TBool b -> deliver stack depthRef rootRef hasRootRef errRef i (JBool b)
              TNull -> deliver stack depthRef rootRef hasRootRef errRef i JNull
          void (STRef.write (i + 1) idxRef)
      )
    mErr <- STRef.read errRef
    case mErr of
      Just e -> pure (Left e)
      Nothing -> do
        d <- STRef.read depthRef
        if d /= 0 then
          pure (Left (JsonError { offset: len, kind: InvalidTape }))
        else do
          mRoot <- STRef.read rootRef
          case mRoot of
            Just v -> pure (Right v)
            Nothing -> pure (Left (JsonError { offset: 0, kind: InvalidTape }))

-- | Fold over SAX events derived from an indexed Tape without constructing a DOM.
foldSax :: forall acc. (acc -> SaxEvent -> acc) -> acc -> Tape -> acc
foldSax step initAcc (Tape t) = ST.run do
  let bytes = t.source
  let es = t.entries
  let len = Array.length es
  accRef <- STRef.new initAcc
  idxRef <- STRef.new 0
  ST.while
    (map (\i -> i < len) (STRef.read idxRef))
    ( do
        i <- STRef.read idxRef
        acc <- STRef.read accRef
        let
          ev = case unsafePartial (Array.unsafeIndex es i) of
            TStartObject _ -> SaxStartObject
            TEndObject _ -> SaxEndObject
            TStartArray _ -> SaxStartArray
            TEndArray _ -> SaxEndArray
            TKey qp cp _ ->
              case decodeTapeString bytes qp cp of
                Right k -> SaxKey k
                Left _ -> SaxKey ""
            TString qp cp _ ->
              case decodeTapeString bytes qp cp of
                Right s -> SaxString s
                Left _ -> SaxString ""
            TInt n -> SaxInt n
            TBigInt s e -> SaxBigInt (decodeBigIntSpan bytes s e)
            TNumber n -> SaxNumber n
            TBool b -> SaxBool b
            TNull -> SaxNull
        void (STRef.write (step acc ev) accRef)
        void (STRef.write (i + 1) idxRef)
    )
  STRef.read accRef
