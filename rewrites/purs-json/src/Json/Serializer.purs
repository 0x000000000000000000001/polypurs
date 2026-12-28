module Json.Serializer
  ( stringify
  , stringifyPretty
  , stringifyWith
  , escapeJsonString
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Enum (fromEnum)
import Data.Int.Bits ((.&.), (.|.))
import Data.Maybe (Maybe(..))
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Data.String.Common as StringCommon
import Data.Tuple (Tuple(..), fst)
import Json.Number (formatJsonNumber)
import Json.Types (FormatOptions, Json(..), defaultFormatOptions)
import Json.Utf8 (isSurrogate)
import Partial.Unsafe (unsafePartial)

unsafeIdx :: forall a. Array a -> Int -> a
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Canonical compact RFC 8259 serialization (preserves `-0.0`, 64-bit ints, and key order).
stringify :: Json -> String
stringify = stringifyWith defaultFormatOptions

-- | Pretty-printed RFC 8259 serialization with `spaces` indentation per nesting level.
stringifyPretty :: Int -> Json -> String
stringifyPretty spaces = stringifyWith (defaultFormatOptions { indent = max 0 spaces })

-- | Explicit serialization work item so arbitrarily deep JSON serializes
-- | iteratively without consuming native call stack frames.
data SerTask
  = EmitValue Json Int
  | EmitRaw String
  | EmitKeyValue String Json Int Boolean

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
  10 -> "a"
  11 -> "b"
  12 -> "c"
  13 -> "d"
  14 -> "e"
  15 -> "f"
  _ -> "0"

-- | Check whether a CodePoint array needs any JSON string escaping or surrogate sanitization.
needsEscapeCps :: Array CodePoint -> Int -> Int -> Boolean
needsEscapeCps cps len i
  | i >= len = false
  | otherwise =
      let c = fromEnum (unsafeIdx cps i)
      in if c < 0x20 || c == 0x22 || c == 0x5C || isSurrogate c then true
         else needsEscapeCps cps len (i + 1)

-- | Pure zero-LUT 4x SWAR ASCII escape scanner (zero CAF/TLS, zero table loads,
-- | zero PursString clone via `__sborrow_ascii` on purust and `___gopurs_ascii` on gopurs).
-- | Single sign-bit check verifies all 4 chars are in [0x20, 0x7F].
-- | Returns: 0 = clean ASCII, 1 = needs escape, -1 = saw code unit >= 0x80.
scanEscapeAscii4 :: String -> Int -> Int -> Int -> Int
scanEscapeAscii4 s limit4 len i
  | i < limit4 =
      case CodeUnits.charAt i s of
        Nothing -> 0
        Just ch0 -> case CodeUnits.charAt (i + 1) s of
          Nothing -> 0
          Just ch1 -> case CodeUnits.charAt (i + 2) s of
            Nothing -> 0
            Just ch2 -> case CodeUnits.charAt (i + 3) s of
              Nothing -> 0
              Just ch3 ->
                let
                  c0 = fromEnum ch0
                  c1 = fromEnum ch1
                  c2 = fromEnum ch2
                  c3 = fromEnum ch3
                  rangeMask =
                    (c0 - 32) .|. (127 - c0)
                      .|. (c1 - 32) .|. (127 - c1)
                      .|. (c2 - 32) .|. (127 - c2)
                      .|. (c3 - 32) .|. (127 - c3)
                in
                  if rangeMask >= 0 then
                    if c0 /= 34 && c1 /= 34 && c2 /= 34 && c3 /= 34
                      && c0 /= 92 && c1 /= 92 && c2 /= 92 && c3 /= 92
                    then
                      scanEscapeAscii4 s limit4 len (i + 4)
                    else
                      1
                  else if ((c0 .|. c1 .|. c2 .|. c3) .&. (-128)) /= 0 then
                    -1
                  else
                    1
  | i >= len = 0
  | otherwise = case CodeUnits.charAt i s of
      Nothing -> 0
      Just ch ->
        let c = fromEnum ch
        in if ((c - 32) .|. (127 - c)) >= 0 then
             if c /= 34 && c /= 92 then scanEscapeAscii4 s limit4 len (i + 1)
             else 1
           else if c >= 128 then
             -1
           else
             1

-- | Escape a PureScript String as a quoted RFC 8259 JSON string literal.
-- | Fast path: if no control char, quote, backslash, or lone UTF-16 surrogate
-- | is present, wraps `s` directly. Non-ASCII strings are decoded to CodePoints
-- | at most once (reusing the same `cps` array for escaping if needed).
escapeJsonString :: String -> String
escapeJsonString s =
  let
    len = CodeUnits.length s
    r = scanEscapeAscii4 s (len - 3) len 0
  in if r == 0 then
       "\"" <> s <> "\""
     else if r == 1 then
       escapeJsonStringFromCps (CodePoints.toCodePointArray s)
     else
       let cps = CodePoints.toCodePointArray s
       in if needsEscapeCps cps (Array.length cps) 0 then
            escapeJsonStringFromCps cps
          else
            "\"" <> s <> "\""

escapeJsonStringFromCps :: Array CodePoint -> String
escapeJsonStringFromCps cps = ST.run do
  let len = Array.length cps
  parts <- STArray.new
  void (STArray.push "\"" parts)
  chunkStartRef <- STRef.new 0
  ST.for 0 len \i -> do
    let c = fromEnum (unsafeIdx cps i)
    if c < 0x20 || c == 0x22 || c == 0x5C || isSurrogate c then do
      cs <- STRef.read chunkStartRef
      if i > cs then
        void (STArray.push (CodePoints.fromCodePointArray (Array.slice cs i cps)) parts)
      else pure unit
      let
        esc =
          if isSurrogate c then "\xFFFD"
          else case c of
            0x22 -> "\\\""
            0x5C -> "\\\\"
            0x08 -> "\\b"
            0x0C -> "\\f"
            0x0A -> "\\n"
            0x0D -> "\\r"
            0x09 -> "\\t"
            _ -> "\\u00" <> hexDigit (c / 16) <> hexDigit (c `mod` 16)
      void (STArray.push esc parts)
      void (STRef.write (i + 1) chunkStartRef)
    else
      pure unit
  cs <- STRef.read chunkStartRef
  if len > cs then
    void (STArray.push (CodePoints.fromCodePointArray (Array.slice cs len cps)) parts)
  else pure unit
  void (STArray.push "\"" parts)
  frozen <- STArray.unsafeFreeze parts
  pure (StringCommon.joinWith "" frozen)

-- | Escape a JSON object key with its trailing colon in one combined string on the fast path.
escapeJsonKeyCompact :: String -> String
escapeJsonKeyCompact s =
  let
    len = CodeUnits.length s
    r = scanEscapeAscii4 s (len - 3) len 0
  in if r == 0 then
       "\"" <> s <> "\":"
     else if r == 1 then
       escapeJsonStringFromCps (CodePoints.toCodePointArray s) <> ":"
     else
       let cps = CodePoints.toCodePointArray s
       in if needsEscapeCps cps (Array.length cps) 0 then
            escapeJsonStringFromCps cps <> ":"
          else
            "\"" <> s <> "\":"

escapeJsonKeyColon :: String -> String -> String
escapeJsonKeyColon s colon =
  let
    len = CodeUnits.length s
    r = scanEscapeAscii4 s (len - 3) len 0
  in if r == 0 then
       "\"" <> s <> "\"" <> colon
     else if r == 1 then
       escapeJsonStringFromCps (CodePoints.toCodePointArray s) <> colon
     else
       let cps = CodePoints.toCodePointArray s
       in if needsEscapeCps cps (Array.length cps) 0 then
            escapeJsonStringFromCps cps <> colon
          else
            "\"" <> s <> "\"" <> colon

makeIndent :: Int -> String
makeIndent n
  | n <= 0 = ""
  | otherwise = go n ""
  where
  go k acc
    | k <= 0 = acc
    | k >= 8 = go (k - 8) (acc <> "        ")
    | k >= 4 = go (k - 4) (acc <> "    ")
    | k >= 2 = go (k - 2) (acc <> "  ")
    | otherwise = go (k - 1) (acc <> " ")

-- | Maximum direct recursion depth before switching to the explicit work stack.
-- | Keeps native stack usage bounded across all runtimes (including Python) while
-- | eliminating heap-allocated worklist frames for normal JSON documents.
maxDirectSerDepth :: Int
maxDirectSerDepth = 128

-- | Format a scalar Json value directly, returning Nothing for containers.
formatScalarOpt :: Boolean -> Boolean -> Json -> Maybe String
formatScalarOpt preserveNegZero jsCompat = case _ of
  JNull -> Just "null"
  JBool true -> Just "true"
  JBool false -> Just "false"
  JInt n -> Just (show n)
  JBigInt s -> Just s
  JNumber n -> Just (formatJsonNumber preserveNegZero jsCompat n)
  JString s -> Just (escapeJsonString s)
  JArray _ -> Nothing
  JObject _ -> Nothing

-- | Fast inline check for normal finite non-zero floats in [0.0001, 1e12) where
-- | `show n` is directly canonical RFC 8259 JSON (NaN, +-Inf, +-0.0 all return false).
-- | Allows AOT backends to fuse `show n` directly into string builders (`purust_show_number_into`).
isFastShowNum :: Number -> Boolean
isFastShowNum n =
  let a = if n < 0.0 then negate n else n
  in a >= 0.0001 && a < 1000000000000.0

-- | Serialize any Json value according to `FormatOptions` into a linear
-- | `STArray String` chunk buffer (push-only, consumed solely by `StringCommon.joinWith ""`
-- | so AOT StringBuilder fusion triggers automatically), using direct recursion for normal
-- | depths and falling back to an explicit work stack beyond `maxDirectSerDepth`.
stringifyWith :: FormatOptions -> Json -> String
stringifyWith opts root = ST.run do
  let indentStep = opts.indent
  let pretty = indentStep > 0
  let sortKeys = opts.sortKeys
  let preserveNegZero = opts.preserveNegZero
  let jsCompat = opts.jsCompatNumbers
  if not pretty && not sortKeys then
    case formatScalarOpt preserveNegZero jsCompat root of
      Just s -> pure s
      Nothing -> do
        out <- STArray.new
        deepRef <- STRef.new 0
        emitCompact preserveNegZero jsCompat out deepRef root 0
        deep <- STRef.read deepRef
        if deep == 0 then do
          frozen <- STArray.unsafeFreeze out
          pure (StringCommon.joinWith "" frozen)
        else do
          out2 <- STArray.new
          emitIterative 0 false false preserveNegZero jsCompat out2 root 0
          frozen2 <- STArray.unsafeFreeze out2
          pure (StringCommon.joinWith "" frozen2)
  else do
    out <- STArray.new
    emitGeneral indentStep pretty sortKeys preserveNegZero jsCompat out root 0 0
    frozen <- STArray.unsafeFreeze out
    pure (StringCommon.joinWith "" frozen)

-- | Purely self-recursive compact emitter with zero prefix-string parameter churn:
-- | uses strictly discarded `STArray.push` calls (unlocking STStringBuilder fusion
-- | on purust and gopurs) across all scalar and container nodes uniformly.
emitCompact
  :: forall r
   . Boolean
  -> Boolean
  -> STArray r String
  -> STRef.STRef r Int
  -> Json
  -> Int
  -> ST.ST r Unit
emitCompact preserveNegZero jsCompat out deepRef val depth = do
  if depth >= maxDirectSerDepth then do
    _ <- STRef.write 1 deepRef
    pure unit
  else case val of
    JNull -> do
      _ <- STArray.push "null" out
      pure unit
    JBool true -> do
      _ <- STArray.push "true" out
      pure unit
    JBool false -> do
      _ <- STArray.push "false" out
      pure unit
    JInt n -> do
      _ <- STArray.push (show n) out
      pure unit
    JBigInt s -> do
      _ <- STArray.push s out
      pure unit
    JNumber n ->
      if not jsCompat && isFastShowNum n then do
        _ <- STArray.push (show n) out
        pure unit
      else do
        _ <- STArray.push (formatJsonNumber preserveNegZero jsCompat n) out
        pure unit
    JString s -> do
      _ <- STArray.push (escapeJsonString s) out
      pure unit
    JArray elems -> do
      let len = Array.length elems
      if len == 0 then do
        _ <- STArray.push "[]" out
        pure unit
      else do
        let nextDepth = depth + 1
        _ <- STArray.push "[" out
        emitCompact preserveNegZero jsCompat out deepRef (unsafeIdx elems 0) nextDepth
        ST.for 1 len \i -> do
          _ <- STArray.push "," out
          emitCompact preserveNegZero jsCompat out deepRef (unsafeIdx elems i) nextDepth
        _ <- STArray.push "]" out
        pure unit
    JObject pairs -> do
      let len = Array.length pairs
      if len == 0 then do
        _ <- STArray.push "{}" out
        pure unit
      else do
        let nextDepth = depth + 1
        let Tuple k0 v0 = unsafeIdx pairs 0
        _ <- STArray.push ("{" <> escapeJsonKeyCompact k0) out
        emitCompact preserveNegZero jsCompat out deepRef v0 nextDepth
        ST.for 1 len \i -> do
          let Tuple k v = unsafeIdx pairs i
          _ <- STArray.push ("," <> escapeJsonKeyCompact k) out
          emitCompact preserveNegZero jsCompat out deepRef v nextDepth
        _ <- STArray.push "}" out
        pure unit

emitGeneral
  :: forall r
   . Int -> Boolean -> Boolean -> Boolean -> Boolean -> STArray r String -> Json -> Int -> Int -> ST.ST r Unit
emitGeneral indentStep pretty sortKeys preserveNegZero jsCompat out val nesting depth = do
  if nesting >= maxDirectSerDepth then do
    emitIterative indentStep pretty sortKeys preserveNegZero jsCompat out val depth
    pure unit
  else case val of
    JNull -> do
      _ <- STArray.push "null" out
      pure unit
    JBool true -> do
      _ <- STArray.push "true" out
      pure unit
    JBool false -> do
      _ <- STArray.push "false" out
      pure unit
    JInt n -> do
      _ <- STArray.push (show n) out
      pure unit
    JBigInt s -> do
      _ <- STArray.push s out
      pure unit
    JNumber n -> do
      _ <- STArray.push (formatJsonNumber preserveNegZero jsCompat n) out
      pure unit
    JString s -> do
      _ <- STArray.push (escapeJsonString s) out
      pure unit
    JArray elems -> do
      let len = Array.length elems
      if len == 0 then do
        _ <- STArray.push "[]" out
        pure unit
      else do
        let nextDepth = depth + indentStep
        let nextNest = nesting + 1
        let sep = if pretty then ",\n" <> makeIndent nextDepth else ","
        _ <- STArray.push (if pretty then "[\n" <> makeIndent nextDepth else "[") out
        emitGeneral indentStep pretty sortKeys preserveNegZero jsCompat out (unsafeIdx elems 0) nextNest nextDepth
        ST.for 1 len \i -> do
          _ <- STArray.push sep out
          emitGeneral indentStep pretty sortKeys preserveNegZero jsCompat out (unsafeIdx elems i) nextNest nextDepth
        _ <- STArray.push (if pretty then "\n" <> makeIndent depth <> "]" else "]") out
        pure unit
    JObject pairsRaw -> do
      let pairs = if sortKeys then Array.sortWith fst pairsRaw else pairsRaw
      let len = Array.length pairs
      if len == 0 then do
        _ <- STArray.push "{}" out
        pure unit
      else do
        let nextDepth = depth + indentStep
        let nextNest = nesting + 1
        let sep = if pretty then ",\n" <> makeIndent nextDepth else ","
        let colon = if pretty then ": " else ":"
        _ <- STArray.push (if pretty then "{\n" <> makeIndent nextDepth else "{") out
        let Tuple k0 v0 = unsafeIdx pairs 0
        _ <- STArray.push (escapeJsonKeyColon k0 colon) out
        emitGeneral indentStep pretty sortKeys preserveNegZero jsCompat out v0 nextNest nextDepth
        ST.for 1 len \i -> do
          let Tuple k v = unsafeIdx pairs i
          _ <- STArray.push sep out
          _ <- STArray.push (escapeJsonKeyColon k colon) out
          emitGeneral indentStep pretty sortKeys preserveNegZero jsCompat out v nextNest nextDepth
        _ <- STArray.push (if pretty then "\n" <> makeIndent depth <> "}" else "}") out
        pure unit

emitIterative
  :: forall r
   . Int -> Boolean -> Boolean -> Boolean -> Boolean -> STArray r String -> Json -> Int -> ST.ST r Unit
emitIterative indentStep pretty sortKeys preserveNegZero jsCompat out root initDepth = do
  tasks <- STArray.new
  void (STArray.push (EmitValue root initDepth) tasks)

  ST.while
    ( do
        n <- STArray.length tasks
        pure (n > 0)
    )
    ( do
        mTask <- STArray.pop tasks
        case mTask of
          Nothing -> pure unit
          Just (EmitRaw s) ->
            void (STArray.push s out)
          Just (EmitKeyValue k v nextDepth isFirst) -> do
            if isFirst then
              when pretty (void (STArray.push ("\n" <> makeIndent nextDepth) out))
            else
              void (STArray.push (if pretty then ",\n" <> makeIndent nextDepth else ",") out)
            void (STArray.push (escapeJsonString k) out)
            void (STArray.push (if pretty then ": " else ":") out)
            void (STArray.push (EmitValue v nextDepth) tasks)
          Just (EmitValue val depth) ->
            case val of
              JNull -> void (STArray.push "null" out)
              JBool true -> void (STArray.push "true" out)
              JBool false -> void (STArray.push "false" out)
              JInt n -> void (STArray.push (show n) out)
              JBigInt s -> void (STArray.push s out)
              JNumber n -> void (STArray.push (formatJsonNumber preserveNegZero jsCompat n) out)
              JString s -> void (STArray.push (escapeJsonString s) out)
              JArray elems -> do
                let len = Array.length elems
                if len == 0 then
                  void (STArray.push "[]" out)
                else do
                  void (STArray.push "[" out)
                  let nextDepth = depth + indentStep
                  void (STArray.push (EmitRaw (if pretty then "\n" <> makeIndent depth <> "]" else "]")) tasks)
                  pushArrayTasks elems len nextDepth pretty tasks
              JObject pairsRaw -> do
                let pairs = if sortKeys then Array.sortWith fst pairsRaw else pairsRaw
                let len = Array.length pairs
                if len == 0 then
                  void (STArray.push "{}" out)
                else do
                  void (STArray.push "{" out)
                  let nextDepth = depth + indentStep
                  void (STArray.push (EmitRaw (if pretty then "\n" <> makeIndent depth <> "}" else "}")) tasks)
                  pushObjectTasks pairs len nextDepth tasks
    )

pushArrayTasks :: forall r. Array Json -> Int -> Int -> Boolean -> STArray r SerTask -> ST.ST r Unit
pushArrayTasks elems len nextDepth pretty tasks = do
  iRef <- STRef.new (len - 1)
  ST.while
    ( do
        i <- STRef.read iRef
        pure (i >= 0)
    )
    ( do
        i <- STRef.read iRef
        let v = unsafeIdx elems i
        void (STArray.push (EmitValue v nextDepth) tasks)
        if i > 0 then
          void (STArray.push (EmitRaw (if pretty then ",\n" <> makeIndent nextDepth else ",")) tasks)
        else
          when pretty (void (STArray.push (EmitRaw ("\n" <> makeIndent nextDepth)) tasks))
        void (STRef.write (i - 1) iRef)
    )

pushObjectTasks :: forall r. Array (Tuple String Json) -> Int -> Int -> STArray r SerTask -> ST.ST r Unit
pushObjectTasks pairs len nextDepth tasks = do
  iRef <- STRef.new (len - 1)
  ST.while
    ( do
        i <- STRef.read iRef
        pure (i >= 0)
    )
    ( do
        i <- STRef.read iRef
        let Tuple k v = unsafeIdx pairs i
        void (STArray.push (EmitKeyValue k v nextDepth (i == 0)) tasks)
        void (STRef.write (i - 1) iRef)
    )
