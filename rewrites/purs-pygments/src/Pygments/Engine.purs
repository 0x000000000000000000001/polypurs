module Pygments.Engine
  ( LexerOptions
  , defaultLexerOptions
  , HtmlOptions
  , defaultHtmlOptions
  , HtmlTables
  , defaultHtmlTables
  , buildHtmlTables
  , StateStack
  , newStateStack
  , peekState
  , pushState
  , popState
  , popStates
  , resetState
  , TokenSink
  , newHtmlSink
  , newCollectSink
  , emitTok
  , finishHtmlSink
  , finishCollectSink
  , preprocessInput
  , toCodeArray
  , at
  , atEnd
  , pack2
  , pack3
  , pack4
  , isDigit
  , isHexDigit
  , isOctDigit
  , isBinDigit
  , isAsciiAlpha
  , isAsciiWord
  , isUnicodeWhitespace
  , isHorizWhitespace
  , isUnicodeWord
  , isUnicodeIdentStart
  , isUnicodeIdentCont
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Char (fromCharCode, toCharCode)
import Data.Maybe (Maybe(..), isJust)
import Data.String as String
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Partial.Unsafe (unsafePartial)
import Pygments.Token (Token, idToTok, shortClassById, tidText, tidToken, tokenCount)
import Unsafe.Coerce (unsafeCoerce)

type LexerOptions =
  { stripnl :: Boolean
  , stripall :: Boolean
  , ensurenl :: Boolean
  , tabsize :: Int
  }

defaultLexerOptions :: LexerOptions
defaultLexerOptions =
  { stripnl: true
  , stripall: false
  , ensurenl: true
  , tabsize: 0
  }

type HtmlOptions =
  { cssClass :: String
  , classPrefix :: String
  , nowrap :: Boolean
  , lineSeparator :: String
  }

defaultHtmlOptions :: HtmlOptions
defaultHtmlOptions =
  { cssClass: "highlight"
  , classPrefix: ""
  , nowrap: false
  , lineSeparator: "\n"
  }

type HtmlTables =
  { openTable :: Array String
  , switchTable :: Array String
  , prefix :: String
  , suffix :: String
  , lineSep :: String
  , closeNl :: String
  }

buildHtmlTables :: HtmlOptions -> HtmlTables
buildHtmlTables opts =
  let
    openTable = ST.run do
      arr <- STArray.new
      ST.for 0 tokenCount \i -> do
        let cls = shortClassById i
        let s = if cls == "" then "" else "<span class=\"" <> opts.classPrefix <> cls <> "\">"
        void (STArray.push s arr)
      STArray.unsafeFreeze arr
    switchTable = ST.run do
      arr <- STArray.new
      ST.for 0 tokenCount \i -> do
        let open = unsafePartial (Array.unsafeIndex openTable i)
        void (STArray.push ("</span>" <> open) arr)
      STArray.unsafeFreeze arr
    divOpen =
      if opts.cssClass == "" then "<div>"
      else "<div class=\"" <> opts.cssClass <> "\">"
    prefix = if opts.nowrap then "" else divOpen <> "<pre><span></span>"
    suffix = if opts.nowrap then "" else "</pre></div>\n"
    closeNl = "</span>" <> opts.lineSeparator
  in
    { openTable, switchTable, prefix, suffix, lineSep: opts.lineSeparator, closeNl }

defaultHtmlTables :: HtmlTables
defaultHtmlTables = buildHtmlTables defaultHtmlOptions

-- | Pre-allocated 1-character ASCII string table (0..127) to avoid per-token
-- | substring allocation for punctuation, spaces, operators, and single-letter names.
asciiCharTable :: Array String
asciiCharTable = ST.run do
  arr <- STArray.new
  ST.for 0 128 \i ->
    case fromCharCode i of
      Just ch -> void (STArray.push (CU.singleton ch) arr)
      Nothing -> void (STArray.push "" arr)
  STArray.unsafeFreeze arr

-- ---------------------------------------------------------------------------
-- Zero-Allocation Unboxed State Stack (Pygments RegexLexer stack semantics)
-- ---------------------------------------------------------------------------

type StateStack r =
  { arr :: STArray r Int
  , top :: STRef r Int
  , cap :: STRef r Int
  , cur :: STRef r Int
  , root :: Int
  }

newStateStack :: forall r. Int -> ST r (StateStack r)
newStateStack rootState = do
  arr <- STArray.new
  _ <- STArray.push rootState arr
  top <- STRef.new 1
  cap <- STRef.new 1
  cur <- STRef.new rootState
  pure { arr, top, cap, cur, root: rootState }

peekState :: forall r. StateStack r -> ST r Int
peekState st = STRef.read st.cur

pushState :: forall r. StateStack r -> Int -> ST r Unit
pushState st s = do
  t <- STRef.read st.top
  c <- STRef.read st.cap
  _ <- STRef.write s st.cur
  if t < c then do
    unsafePartial (STArrayP.poke t s st.arr)
    void (STRef.write (t + 1) st.top)
  else do
    _ <- STArray.push s st.arr
    _ <- STRef.write (t + 1) st.top
    void (STRef.write (c + 1) st.cap)

popState :: forall r. StateStack r -> ST r Unit
popState st = do
  t <- STRef.read st.top
  if t > 1 then do
    let nextT = t - 1
    _ <- STRef.write nextT st.top
    prev <- unsafePartial (STArrayP.peek (nextT - 1) st.arr)
    void (STRef.write prev st.cur)
  else pure unit

popStates :: forall r. StateStack r -> Int -> ST r Unit
popStates st n = do
  t <- STRef.read st.top
  let nextT = if t - n < 1 then 1 else t - n
  _ <- STRef.write nextT st.top
  prev <- unsafePartial (STArrayP.peek (nextT - 1) st.arr)
  void (STRef.write prev st.cur)

resetState :: forall r. StateStack r -> ST r Unit
resetState st = do
  unsafePartial (STArrayP.poke 0 st.root st.arr)
  _ <- STRef.write 1 st.top
  void (STRef.write st.root st.cur)

-- ---------------------------------------------------------------------------
-- Single Packed Unboxed Span Sink + Single-Loop Cache-Hot HTML Renderer
-- ---------------------------------------------------------------------------

-- | Compact unboxed span sink used during lexing.
-- | Encodes contiguous spans of length < 8,388,608 as a single Int `len * 128 + cid`
-- | in one flat STArray Int (with a negative sentinel `-(cid + 1)` followed by
-- | explicit `start` and `end` for gaps or giant tokens), cutting STArray pushes 3x.
type TokenSink r =
  { coalesce :: Boolean
  , codes :: Array Int
  , spans :: STArray r Int
  , lastOutEnd :: STRef r Int
  , pendTok :: STRef r Int
  , pendStart :: STRef r Int
  , pendEnd :: STRef r Int
  }

newHtmlSink :: forall r. Array Int -> ST r (TokenSink r)
newHtmlSink codes = do
  spans <- STArray.new
  lastOutEnd <- STRef.new 0
  pendTok <- STRef.new (-1)
  pendStart <- STRef.new 0
  pendEnd <- STRef.new 0
  pure { coalesce: true, codes, spans, lastOutEnd, pendTok, pendStart, pendEnd }

newCollectSink :: forall r. Array Int -> ST r (TokenSink r)
newCollectSink codes = do
  spans <- STArray.new
  lastOutEnd <- STRef.new 0
  pendTok <- STRef.new (-1)
  pendStart <- STRef.new 0
  pendEnd <- STRef.new 0
  pure { coalesce: false, codes, spans, lastOutEnd, pendTok, pendStart, pendEnd }

pushSpan :: forall r. TokenSink r -> Int -> Int -> Int -> ST r Unit
pushSpan sink cid s e = do
  le <- STRef.read sink.lastOutEnd
  let slen = e - s
  if s == le && slen < 8388608 then do
    _ <- STArray.push (slen * 128 + cid) sink.spans
    void (STRef.write e sink.lastOutEnd)
  else do
    _ <- STArray.push (-(cid + 1)) sink.spans
    _ <- STArray.push s sink.spans
    _ <- STArray.push e sink.spans
    void (STRef.write e sink.lastOutEnd)

-- | Emit a token covering [start, end).
-- | When `coalesce` is true (HtmlStream), contiguous tokens sharing the same CSS class
-- | coalesce via a single STRef write; transitions push 1 packed unboxed Int.
emitTok :: forall r. TokenSink r -> Int -> Int -> Int -> ST r Unit
emitTok sink tokId start end = do
  pt <- STRef.read sink.pendTok
  if end <= start then
    pure unit
  else if sink.coalesce then do
    let cid = if tokId == tidToken || tokId == tidText then 0 else tokId
    pe <- STRef.read sink.pendEnd
    if pt == cid && pe == start then
      void (STRef.write end sink.pendEnd)
    else do
      if pt >= 0 then do
        ps <- STRef.read sink.pendStart
        pushSpan sink pt ps pe
      else
        pure unit
      _ <- STRef.write cid sink.pendTok
      _ <- STRef.write start sink.pendStart
      void (STRef.write end sink.pendEnd)
  else
    pushSpan sink tokId start end

-- | Render all coalesced unboxed spans to HTML in ONE tight ST.while loop so the output
-- | STArray lock, slice pointers, lookup tables, and openTok register are all hoisted.
finishHtmlSink :: forall r. TokenSink r -> String -> HtmlTables -> ST r String
finishHtmlSink sink src tables = do
  pt <- STRef.read sink.pendTok
  if pt >= 0 then do
    ps <- STRef.read sink.pendStart
    pe <- STRef.read sink.pendEnd
    pushSpan sink pt ps pe
    void (STRef.write (-1) sink.pendTok)
  else pure unit
  spansArr <- STArray.unsafeFreeze sink.spans
  let nSpans = Array.length spansArr
  let codes = sink.codes
  let openTable = tables.openTable
  let switchTable = tables.switchTable
  let closeNl = tables.closeNl
  let lineSep = tables.lineSep
  let ascii = asciiCharTable
  out <- STArray.new
  if tables.prefix /= "" then void (STArray.push tables.prefix out) else pure unit
  openTokRef <- STRef.new (-1)
  kRef <- STRef.new 0
  curPosRef <- STRef.new 0
  scanRef <- STRef.new 0
  specRef <- STRef.new (-1)
  ST.while ((\k -> k < nSpans) <$> STRef.read kRef) do
    k <- STRef.read kRef
    let packed = unsafePartial (Array.unsafeIndex spansArr k)
    cid <-
      if packed >= 0 then pure (packed `mod` 128)
      else pure (-(packed) - 1)
    pStart <-
      if packed >= 0 then STRef.read curPosRef
      else pure (unsafePartial (Array.unsafeIndex spansArr (k + 1)))
    pEnd <-
      if packed >= 0 then pure (pStart + packed / 128)
      else pure (unsafePartial (Array.unsafeIndex spansArr (k + 2)))
    _ <- STRef.write (if packed >= 0 then k + 1 else k + 3) kRef
    _ <- STRef.write pEnd curPosRef
    ot <- STRef.read openTokRef
    if pEnd == pStart + 1 then do
      let c = unsafePartial (Array.unsafeIndex codes pStart)
      if c == 0x0A then
        if ot > 0 then do
          _ <- STArray.push closeNl out
          void (STRef.write (-1) openTokRef)
        else do
          _ <- STArray.push lineSep out
          if ot == 0 then void (STRef.write (-1) openTokRef) else pure unit
      else do
        if ot < 0 then do
          if cid > 0 then void (STArray.push (unsafePartial (Array.unsafeIndex openTable cid)) out) else pure unit
          void (STRef.write cid openTokRef)
        else if ot /= cid then do
          if ot > 0 then
            void (STArray.push (unsafePartial (Array.unsafeIndex switchTable cid)) out)
          else
            void (STArray.push (unsafePartial (Array.unsafeIndex openTable cid)) out)
          void (STRef.write cid openTokRef)
        else
          pure unit
        let
          chStr =
            if c == 0x26 then "&amp;"
            else if c == 0x3C then "&lt;"
            else if c == 0x3E then "&gt;"
            else if c < 128 then unsafePartial (Array.unsafeIndex ascii c)
            else CU.slice pStart pEnd src
        void (STArray.push chStr out)
    else do
      -- Inline HTML-special scan sharing the hoisted `codes` slice
      _ <- STRef.write pStart scanRef
      _ <- STRef.write (-1) specRef
      ST.while ((\si -> si < pEnd) <$> STRef.read scanRef) do
        si <- STRef.read scanRef
        let sc = unsafePartial (Array.unsafeIndex codes si)
        if sc == 0x0A || sc == 0x26 || sc == 0x3C || sc == 0x3E then do
          _ <- STRef.write si specRef
          void (STRef.write pEnd scanRef)
        else
          void (STRef.write (si + 1) scanRef)
      specIdx <- STRef.read specRef
      if specIdx < 0 then do
        if ot < 0 then do
          if cid > 0 then void (STArray.push (unsafePartial (Array.unsafeIndex openTable cid)) out) else pure unit
          _ <- STRef.write cid openTokRef
          void (STArray.push (CU.slice pStart pEnd src) out)
        else if ot /= cid then do
          if ot > 0 then
            void (STArray.push (unsafePartial (Array.unsafeIndex switchTable cid)) out)
          else
            void (STArray.push (unsafePartial (Array.unsafeIndex openTable cid)) out)
          _ <- STRef.write cid openTokRef
          void (STArray.push (CU.slice pStart pEnd src) out)
        else
          void (STArray.push (CU.slice pStart pEnd src) out)
      else do
        nextOt <- flushRunGeneral src codes tables out ot cid pStart pEnd specIdx
        void (STRef.write nextOt openTokRef)
  ot <- STRef.read openTokRef
  if ot > 0 then
    void (STArray.push closeNl out)
  else if ot == 0 then
    void (STArray.push lineSep out)
  else pure unit
  if tables.suffix /= "" then void (STArray.push tables.suffix out) else pure unit
  parts <- STArray.unsafeFreeze out
  pure (String.joinWith "" parts)

finishCollectSink :: forall r. TokenSink r -> String -> ST r (Array Token)
finishCollectSink sink src = do
  spansArr <- STArray.unsafeFreeze sink.spans
  let nSpans = Array.length spansArr
  out <- STArray.new
  kRef <- STRef.new 0
  curPosRef <- STRef.new 0
  ST.while ((\k -> k < nSpans) <$> STRef.read kRef) do
    k <- STRef.read kRef
    let packed = unsafePartial (Array.unsafeIndex spansArr k)
    if packed >= 0 then do
      let tid = packed `mod` 128
      s <- STRef.read curPosRef
      let e = s + packed / 128
      _ <- STRef.write e curPosRef
      _ <- STRef.write (k + 1) kRef
      void (STArray.push { tokenType: idToTok tid, value: CU.slice s e src } out)
    else do
      let tid = -(packed) - 1
      let s = unsafePartial (Array.unsafeIndex spansArr (k + 1))
      let e = unsafePartial (Array.unsafeIndex spansArr (k + 2))
      _ <- STRef.write e curPosRef
      _ <- STRef.write (k + 3) kRef
      void (STArray.push { tokenType: idToTok tid, value: CU.slice s e src } out)
  STArray.unsafeFreeze out

flushRunGeneral
  :: forall r
   . String
  -> Array Int
  -> HtmlTables
  -> STArray r String
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Int
flushRunGeneral src codes tables out initOpenTok cid pStart pEnd firstSpec = do
  segStartRef <- STRef.new pStart
  iRef <- STRef.new firstSpec
  otRef <- STRef.new initOpenTok
  ST.while ((\i -> i < pEnd) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x0A then do
      segStart <- STRef.read segStartRef
      ot <- STRef.read otRef
      if i > segStart then do
        if ot < 0 then do
          if cid > 0 then void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out) else pure unit
          pushEscapedSlice src codes segStart i out
          if cid > 0 then void (STArray.push tables.closeNl out)
          else void (STArray.push tables.lineSep out)
        else do
          if ot /= cid then
            if ot > 0 then
              void (STArray.push (unsafePartial (Array.unsafeIndex tables.switchTable cid)) out)
            else
              void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out)
          else pure unit
          pushEscapedSlice src codes segStart i out
          if cid > 0 then void (STArray.push tables.closeNl out)
          else void (STArray.push tables.lineSep out)
          void (STRef.write (-1) otRef)
      else do
        if ot > 0 then do
          _ <- STArray.push tables.closeNl out
          void (STRef.write (-1) otRef)
        else do
          _ <- STArray.push tables.lineSep out
          if ot == 0 then void (STRef.write (-1) otRef) else pure unit
      let nextPos = i + 1
      _ <- STRef.write nextPos segStartRef
      void (STRef.write nextPos iRef)
    else
      void (STRef.write (i + 1) iRef)
  segStart <- STRef.read segStartRef
  if pEnd > segStart then do
    ot <- STRef.read otRef
    if ot < 0 then do
      if cid > 0 then void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out) else pure unit
      void (STRef.write cid otRef)
    else if ot /= cid then do
      if ot > 0 then
        void (STArray.push (unsafePartial (Array.unsafeIndex tables.switchTable cid)) out)
      else
        void (STArray.push (unsafePartial (Array.unsafeIndex tables.openTable cid)) out)
      void (STRef.write cid otRef)
    else pure unit
    pushEscapedSlice src codes segStart pEnd out
  else pure unit
  STRef.read otRef

-- | Escape '&', '<', '>' (matching Pygments 2.21.1 html.escape(val, quote=False)).
pushEscapedSlice :: forall r. String -> Array Int -> Int -> Int -> STArray r String -> ST r Unit
pushEscapedSlice src codes start end out = do
  rsRef <- STRef.new start
  ST.for start end \i -> do
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x26 || c == 0x3C || c == 0x3E then do
      rs <- STRef.read rsRef
      if i > rs then void (STArray.push (CU.slice rs i src) out) else pure unit
      let rep = if c == 0x26 then "&amp;" else if c == 0x3C then "&lt;" else "&gt;"
      _ <- STArray.push rep out
      void (STRef.write (i + 1) rsRef)
    else
      pure unit
  rs <- STRef.read rsRef
  if end > rs then void (STArray.push (CU.slice rs end src) out) else pure unit

-- ---------------------------------------------------------------------------
-- Input Preprocessing (exact Pygments Lexer._preprocess_lexer_input)
-- ---------------------------------------------------------------------------

-- | Convert a PureScript String to an unboxed Array Int of UTF-16 code units.
-- | Fast path: when CU.length == CP.length (all BMP/ASCII, no surrogate pairs),
-- | CP.toCodePointArray returns an unboxed Int32/Int64 array directly on Rust/Go
-- | without allocating an intermediate boxed Array Char!
toCodeArray :: String -> Array Int
toCodeArray s =
  if CU.length s == CP.length s then
    unsafeCoerce (CP.toCodePointArray s)
  else
    let
      cs = CU.toCharArray s
      len = Array.length cs
    in
      ST.run do
        arr <- STArray.new
        ST.for 0 len \i ->
          void (STArray.push (toCharCode (unsafePartial (Array.unsafeIndex cs i))) arr)
        STArray.unsafeFreeze arr

-- | Bounds-safe code-unit read returning -1 if out of [0, endOff).
at :: Array Int -> Int -> Int -> Int
at codes i endOff =
  if i >= 0 then
    if i < endOff then unsafePartial (Array.unsafeIndex codes i) else -1
  else -1

-- | Bounds-safe code-unit read for known non-negative index, returning -1 if >= endOff.
atEnd :: Array Int -> Int -> Int -> Int
atEnd codes i endOff =
  if i < endOff then unsafePartial (Array.unsafeIndex codes i) else -1

-- | Pack 2, 3, or 4 ASCII code units (< 128) into a single 28-bit safe Int (-1 if non-ASCII).
pack2 :: Array Int -> Int -> Int
pack2 codes i =
  let
    c0 = unsafePartial (Array.unsafeIndex codes i)
    c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
  in
    if c0 < 128 && c1 < 128 then c0 * 128 + c1 else -1

pack3 :: Array Int -> Int -> Int
pack3 codes i =
  let
    c0 = unsafePartial (Array.unsafeIndex codes i)
    c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
    c2 = unsafePartial (Array.unsafeIndex codes (i + 2))
  in
    if c0 < 128 && c1 < 128 && c2 < 128 then (c0 * 128 + c1) * 128 + c2 else -1

pack4 :: Array Int -> Int -> Int
pack4 codes i =
  let
    c0 = unsafePartial (Array.unsafeIndex codes i)
    c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
    c2 = unsafePartial (Array.unsafeIndex codes (i + 2))
    c3 = unsafePartial (Array.unsafeIndex codes (i + 3))
  in
    if c0 < 128 && c1 < 128 && c2 < 128 && c3 < 128 then
      ((c0 * 128 + c1) * 128 + c2) * 128 + c3
    else -1

preprocessInput :: LexerOptions -> String -> { src :: String, codes :: Array Int }
preprocessInput opts raw =
  let
    hasCr = isJust (CU.indexOf (Pattern "\r") raw)
    rawCodes = toCodeArray raw
    rawLen = Array.length rawCodes
  in
    if not opts.stripall && opts.stripnl && opts.ensurenl && opts.tabsize <= 0 && not hasCr then
      -- Fast path: single toCodeArray conversion, zero redundant re-conversions even
      -- when stripping leading or multiple trailing newlines.
      let
        start0 = if atEnd rawCodes 0 rawLen == 0xFEFF then 1 else 0
        lo = skipLeadingNl rawCodes start0 rawLen
        hi = skipTrailingNl rawCodes lo rawLen
      in
        if hi == lo then
          -- Empty or all-newlines input -> single "\n"
          { src: "\n", codes: [ 0x0A ] }
        else if hi < rawLen then
          -- Input already had >= 1 trailing '\n'; keep exactly one by slicing [lo, hi + 1)!
          if lo == 0 && hi + 1 == rawLen then
            { src: raw, codes: rawCodes }
          else
            { src: CU.slice lo (hi + 1) raw, codes: Array.slice lo (hi + 1) rawCodes }
        else
          -- Input had no trailing '\n'; slice [lo, hi) and append '\n'
          let
            baseSrc = if lo == 0 && hi == rawLen then raw else CU.slice lo hi raw
            baseCodes = if lo == 0 && hi == rawLen then rawCodes else Array.slice lo hi rawCodes
          in
            { src: baseSrc <> "\n", codes: Array.snoc baseCodes 0x0A }
    else
      let
        hasBom = atEnd rawCodes 0 rawLen == 0xFEFF
        s0 = if hasBom then CU.slice 1 rawLen raw else raw
        c0 = if hasBom then Array.slice 1 rawLen rawCodes else rawCodes
        s1 = if hasCr then normalizeCr s0 c0 else s0
        c1 = if hasCr then toCodeArray s1 else c0
        l1 = Array.length c1
        step2 =
          if opts.stripall then
            let
              lo = skipLeadingWs c1 0 l1
              hi = skipTrailingWs c1 lo l1
            in
              if lo == 0 && hi == l1 then { s: s1, c: c1 }
              else { s: CU.slice lo hi s1, c: Array.slice lo hi c1 }
          else if opts.stripnl then
            let
              lo = skipLeadingNl c1 0 l1
              hi = skipTrailingNl c1 lo l1
            in
              if lo == 0 && hi == l1 then { s: s1, c: c1 }
              else { s: CU.slice lo hi s1, c: Array.slice lo hi c1 }
          else
            { s: s1, c: c1 }
        step3 =
          if opts.tabsize > 0 then
            let expanded = expandTabs opts.tabsize step2.s step2.c
            in { s: expanded, c: toCodeArray expanded }
          else step2
        l3 = Array.length step3.c
        needsNl = opts.ensurenl && (l3 == 0 || at step3.c (l3 - 1) l3 /= 0x0A)
        s4 = if needsNl then step3.s <> "\n" else step3.s
        c4 = if needsNl then Array.snoc step3.c 0x0A else step3.c
      in
        { src: s4, codes: c4 }

normalizeCr :: String -> Array Int -> String
normalizeCr s codes =
  let len = Array.length codes
  in
    ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      rsRef <- STRef.new 0
      ST.while ((\i -> i < len) <$> STRef.read iRef) do
        i <- STRef.read iRef
        let c = unsafePartial (Array.unsafeIndex codes i)
        if c == 0x0D then do
          rs <- STRef.read rsRef
          if i > rs then void (STArray.push (CU.slice rs i s) out) else pure unit
          _ <- STArray.push "\n" out
          let nextI = if atEnd codes (i + 1) len == 0x0A then i + 2 else i + 1
          _ <- STRef.write nextI iRef
          void (STRef.write nextI rsRef)
        else
          void (STRef.write (i + 1) iRef)
      rs <- STRef.read rsRef
      if len > rs then void (STArray.push (CU.slice rs len s) out) else pure unit
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

skipLeadingNl :: Array Int -> Int -> Int -> Int
skipLeadingNl codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && atEnd codes i len == 0x0A) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

skipTrailingNl :: Array Int -> Int -> Int -> Int
skipTrailingNl codes lo hi = ST.run do
  iRef <- STRef.new hi
  ST.while ((\i -> i > lo && at codes (i - 1) hi == 0x0A) <$> STRef.read iRef) do
    void (STRef.modify (_ - 1) iRef)
  STRef.read iRef

skipLeadingWs :: Array Int -> Int -> Int -> Int
skipLeadingWs codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isUnicodeWhitespace (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

skipTrailingWs :: Array Int -> Int -> Int -> Int
skipTrailingWs codes lo hi = ST.run do
  iRef <- STRef.new hi
  ST.while ((\i -> i > lo && isUnicodeWhitespace (at codes (i - 1) hi)) <$> STRef.read iRef) do
    void (STRef.modify (_ - 1) iRef)
  STRef.read iRef

expandTabs :: Int -> String -> Array Int -> String
expandTabs tabsize s codes =
  let len = Array.length codes
  in
    ST.run do
      out <- STArray.new
      colRef <- STRef.new 0
      rsRef <- STRef.new 0
      ST.for 0 len \i -> do
        let c = unsafePartial (Array.unsafeIndex codes i)
        if c == 0x09 then do
          rs <- STRef.read rsRef
          if i > rs then void (STArray.push (CU.slice rs i s) out) else pure unit
          col <- STRef.read colRef
          let spaces = tabsize - (col `mod` tabsize)
          _ <- STArray.push (repeatSpaces spaces) out
          _ <- STRef.write (col + spaces) colRef
          void (STRef.write (i + 1) rsRef)
        else if c == 0x0A then
          void (STRef.write 0 colRef)
        else
          void (STRef.modify (_ + 1) colRef)
      rs <- STRef.read rsRef
      if rs == 0 then pure s
      else do
        if len > rs then void (STArray.push (CU.slice rs len s) out) else pure unit
        parts <- STArray.unsafeFreeze out
        pure (String.joinWith "" parts)

repeatSpaces :: Int -> String
repeatSpaces n = ST.run do
  out <- STArray.new
  ST.for 0 n \_ -> void (STArray.push " " out)
  parts <- STArray.unsafeFreeze out
  pure (String.joinWith "" parts)

-- ---------------------------------------------------------------------------
-- Fast Unboxed Character Classification Helpers
-- ---------------------------------------------------------------------------

isDigit :: Int -> Boolean
isDigit c = c >= 0x30 && c <= 0x39

isHexDigit :: Int -> Boolean
isHexDigit c =
  (c >= 0x30 && c <= 0x39)
    || (c >= 0x41 && c <= 0x46)
    || (c >= 0x61 && c <= 0x66)

isOctDigit :: Int -> Boolean
isOctDigit c = c >= 0x30 && c <= 0x37

isBinDigit :: Int -> Boolean
isBinDigit c = c == 0x30 || c == 0x31

isAsciiAlpha :: Int -> Boolean
isAsciiAlpha c =
  (c >= 0x41 && c <= 0x5A) || (c >= 0x61 && c <= 0x7A)

isAsciiWord :: Int -> Boolean
isAsciiWord c =
  (c >= 0x61 && c <= 0x7A)
    || (c >= 0x41 && c <= 0x5A)
    || (c >= 0x30 && c <= 0x39)
    || c == 0x5F

isUnicodeWhitespace :: Int -> Boolean
isUnicodeWhitespace c
  | c < 0 = false
  | c <= 0x20 = c == 0x20 || c == 0x0A || c == 0x09 || c == 0x0D || c == 0x0C || c == 0x0B
  | c < 0x80 = false
  | otherwise =
      c == 0x85 || c == 0xA0 || c == 0x1680
        || (c >= 0x2000 && c <= 0x200A)
        || c == 0x2028 || c == 0x2029 || c == 0x202F || c == 0x205F || c == 0x3000

isHorizWhitespace :: Int -> Boolean
isHorizWhitespace c = c /= 0x0A && isUnicodeWhitespace c

isUnicodeIdentStart :: Int -> Boolean
isUnicodeIdentStart c
  | c < 0 = false
  | c < 0x80 =
      (c >= 0x61 && c <= 0x7A)
        || (c >= 0x41 && c <= 0x5A)
        || c == 0x5F
  | otherwise = isNonAsciiIdentStart c

isUnicodeIdentCont :: Int -> Boolean
isUnicodeIdentCont c
  | c < 0 = false
  | c < 0x80 = isAsciiWord c
  | otherwise = isNonAsciiIdentCont c

isUnicodeWord :: Int -> Boolean
isUnicodeWord = isUnicodeIdentCont

isNonAsciiIdentStart :: Int -> Boolean
isNonAsciiIdentStart c =
  (c >= 0x00C0 && c <= 0x00D6)
    || (c >= 0x00D8 && c <= 0x00F6)
    || (c >= 0x00F8 && c <= 0x02FF)
    || (c >= 0x0370 && c <= 0x037D)
    || (c >= 0x037F && c <= 0x1FFF && c /= 0x1680)
    || (c >= 0x2100 && c <= 0x214F)
    || (c >= 0x2C00 && c <= 0x2FEF)
    || (c >= 0x3001 && c <= 0xD7FF)
    || (c >= 0xF900 && c <= 0xFDCF)
    || (c >= 0xFDF0 && c <= 0xFFFD && c /= 0xFEFF)

isNonAsciiIdentCont :: Int -> Boolean
isNonAsciiIdentCont c =
  isNonAsciiIdentStart c
    || (c >= 0x0300 && c <= 0x036F)
    || c == 0x00B7
    || (c >= 0x203F && c <= 0x2040)
