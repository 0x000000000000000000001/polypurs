module SimdJson.Query
  ( WalkStats
  , skipValue
  , valueTag
  , objectLookup
  , objectLength
  , arrayIndex
  , arrayLength
  , getString
  , getStringBytes
  , getInt32
  , getInt64Pair
  , getFloat
  , getBool
  , isNull
  , walkTapeStats
  , walkTapeViewStats
  , walkTapeFullStrFnv
  , formatFixed6
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST.Partial as STArrayP
import Data.Either (Either(..))
import Data.Int (floor, toNumber)
import Data.Int.Bits (shl, xor, zshr, (.&.))
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import SimdJson.Tape
  ( Tape(..)
  , TapeView(..)
  , strLenOf
  , tagArrStart
  , tagFalse
  , tagFloat
  , tagInt32
  , tagInt64
  , tagKeyBuf
  , tagKeySrc
  , tagNull
  , tagObjStart
  , tagOf
  , tagStrBuf
  , tagStrSrc
  , tagTrue
  , tagUint64
  )
import SimdJson.Types (ErrorKind(..), ParseError(..), mul32)
import SimdJson.Utf8 (stringToUtf8, unsafeByteAt, utf8SliceToString)

-- | Structural statistics and exact checksums computed by walking a flat tape.
-- | Matches C++ simdjson::dom::parser WalkStats 100% bit-for-bit.
type WalkStats =
  { objects :: Int
  , arrays :: Int
  , keys :: Int
  , strings :: Int
  , keyBytes :: Int
  , strBytes :: Int
  , ints :: Int
  , uints :: Int
  , floats :: Int
  , boolsTrue :: Int
  , boolsFalse :: Int
  , nulls :: Int
  , intXorHash :: Int
  , strHash :: Int
  , floatSum :: Number
  , floatAlt :: Number
  }

unsafeNumAt :: Array Number -> Int -> Number
unsafeNumAt arr idx = unsafePartial (Array.unsafeIndex arr idx)

-- | O(1) subtree skip on a flat tape using container open/close jump indices.
-- | Given the tape index of any JSON value, returns the tape index immediately after it.
skipValue :: Tape -> Int -> Int
skipValue (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = t.tapeLen
  | otherwise =
      let tg = tagOf (unsafeByteAt t.tapeTags idx)
      in if tg == tagObjStart || tg == tagArrStart then
           unsafeByteAt t.tapePayloads idx + 1
         else
           idx + 1

-- | 4-bit tag constant at tape index `idx` (or -1 if out of bounds).
valueTag :: Tape -> Int -> Int
valueTag (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = -1
  | otherwise = tagOf (unsafeByteAt t.tapeTags idx)

-- | Zero-allocation byte slice equality against a target key byte array.
bytesEqSlice :: Array Int -> Int -> Array Int -> Int -> Boolean
bytesEqSlice buf off needle nLen = go 0
  where
  go i
    | i >= nLen = true
    | otherwise =
        if unsafeByteAt buf (off + i) == unsafeByteAt needle i then go (i + 1)
        else false

-- | O(k) object key lookup on a flat tape: skips non-matching nested values in O(1)
-- | via tape jump pointers and compares UTF-8 bytes directly without allocating Strings.
-- | Returns the tape index of the matching value (or Nothing).
objectLookup :: Tape -> Int -> String -> Maybe Int
objectLookup tape@(Tape t) objIdx keyStr
  | objIdx < 0 || objIdx >= t.tapeLen = Nothing
  | tagOf (unsafeByteAt t.tapeTags objIdx) /= tagObjStart = Nothing
  | otherwise =
      case stringToUtf8 keyStr of
        Left _ -> Nothing
        Right keyBytes ->
          let
            kLen = Array.length keyBytes
            endIdx = unsafeByteAt t.tapePayloads objIdx
            go cur
              | cur >= endIdx = Nothing
              | otherwise =
                  let
                    tw = unsafeByteAt t.tapeTags cur
                    tg = tagOf tw
                    bLen = strLenOf tw
                    off = unsafeByteAt t.tapePayloads cur
                    valIdx = cur + 1
                  in if bLen == kLen then
                       let
                         matched =
                           if tg == tagKeySrc then bytesEqSlice t.source off keyBytes kLen
                           else if tg == tagKeyBuf then bytesEqSlice t.strBuf off keyBytes kLen
                           else false
                       in if matched then Just valIdx
                          else go (skipValue tape valIdx)
                     else
                       go (skipValue tape valIdx)
          in go (objIdx + 1)

-- | Count direct key-value pairs in the object at `objIdx` (O(k) using O(1) subtree skips).
objectLength :: Tape -> Int -> Int
objectLength tape@(Tape t) objIdx
  | objIdx < 0 || objIdx >= t.tapeLen = 0
  | tagOf (unsafeByteAt t.tapeTags objIdx) /= tagObjStart = 0
  | otherwise =
      let
        endIdx = unsafeByteAt t.tapePayloads objIdx
        go cur acc
          | cur >= endIdx = acc
          | otherwise = go (skipValue tape (cur + 1)) (acc + 1)
      in go (objIdx + 1) 0

-- | Return the tape index of element `n` inside the array at `arrIdx` (O(n) using O(1) skips).
arrayIndex :: Tape -> Int -> Int -> Maybe Int
arrayIndex tape@(Tape t) arrIdx target
  | target < 0 || arrIdx < 0 || arrIdx >= t.tapeLen = Nothing
  | tagOf (unsafeByteAt t.tapeTags arrIdx) /= tagArrStart = Nothing
  | otherwise =
      let
        endIdx = unsafeByteAt t.tapePayloads arrIdx
        go cur n
          | cur >= endIdx = Nothing
          | n == 0 = Just cur
          | otherwise = go (skipValue tape cur) (n - 1)
      in go (arrIdx + 1) target

-- | Count direct elements in the array at `arrIdx` (O(n) using O(1) subtree skips).
arrayLength :: Tape -> Int -> Int
arrayLength tape@(Tape t) arrIdx
  | arrIdx < 0 || arrIdx >= t.tapeLen = 0
  | tagOf (unsafeByteAt t.tapeTags arrIdx) /= tagArrStart = 0
  | otherwise =
      let
        endIdx = unsafeByteAt t.tapePayloads arrIdx
        go cur acc
          | cur >= endIdx = acc
          | otherwise = go (skipValue tape cur) (acc + 1)
      in go (arrIdx + 1) 0

-- | Materialize a string or key at tape index `idx` into a PureScript String.
getString :: Tape -> Int -> Either ParseError String
getString (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = Left (ParseError { offset: idx, kind: UnexpectedEof })
  | otherwise =
      let
        tw = unsafeByteAt t.tapeTags idx
        tg = tagOf tw
        bLen = strLenOf tw
        off = unsafeByteAt t.tapePayloads idx
      in if tg == tagStrSrc || tg == tagKeySrc then
           case utf8SliceToString t.source off bLen of
             Left e -> Left (ParseError { offset: e, kind: InvalidUtf8 })
             Right s -> Right s
         else if tg == tagStrBuf || tg == tagKeyBuf then
           case utf8SliceToString t.strBuf off bLen of
             Left e -> Left (ParseError { offset: e, kind: InvalidUtf8 })
             Right s -> Right s
         else
           Left (ParseError { offset: idx, kind: UnexpectedByte tg })

-- | Extract decoded UTF-8 bytes of a string or key at tape index `idx`.
getStringBytes :: Tape -> Int -> Array Int
getStringBytes (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = []
  | otherwise =
      let
        tw = unsafeByteAt t.tapeTags idx
        tg = tagOf tw
        bLen = strLenOf tw
        off = unsafeByteAt t.tapePayloads idx
      in if tg == tagStrSrc || tg == tagKeySrc then
           Array.slice off (off + bLen) t.source
         else if tg == tagStrBuf || tg == tagKeyBuf then
           Array.slice off (off + bLen) t.strBuf
         else []

getInt32 :: Tape -> Int -> Maybe Int
getInt32 (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = Nothing
  | tagOf (unsafeByteAt t.tapeTags idx) == tagInt32 = Just (unsafeByteAt t.tapePayloads idx)
  | otherwise = Nothing

-- | Read exact 64-bit `(lo32, hi32)` pair for `tagInt32`, `tagInt64`, or `tagUint64`.
getInt64Pair :: Tape -> Int -> Maybe (Tuple Int Int)
getInt64Pair (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = Nothing
  | otherwise =
      let tg = tagOf (unsafeByteAt t.tapeTags idx)
      in if tg == tagInt32 then
           let v = unsafeByteAt t.tapePayloads idx
           in Just (Tuple v (if v < 0 then -1 else 0))
         else if tg == tagInt64 || tg == tagUint64 then
           let p = unsafeByteAt t.tapePayloads idx
           in Just (Tuple (unsafeByteAt t.tapeInt64s p) (unsafeByteAt t.tapeInt64s (p + 1)))
         else Nothing

getFloat :: Tape -> Int -> Maybe Number
getFloat (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = Nothing
  | tagOf (unsafeByteAt t.tapeTags idx) == tagFloat =
      Just (unsafeNumAt t.tapeFloats (unsafeByteAt t.tapePayloads idx))
  | otherwise = Nothing

getBool :: Tape -> Int -> Maybe Boolean
getBool (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = Nothing
  | otherwise =
      let tg = tagOf (unsafeByteAt t.tapeTags idx)
      in if tg == tagTrue then Just true
         else if tg == tagFalse then Just false
         else Nothing

isNull :: Tape -> Int -> Boolean
isNull (Tape t) idx
  | idx < 0 || idx >= t.tapeLen = false
  | otherwise = tagOf (unsafeByteAt t.tapeTags idx) == tagNull

mixI64 :: Int -> Int -> Int
mixI64 lo hi = lo `xor` ((hi `shl` 13) `xor` (hi `zshr` 7) `xor` hi)

strFingerprintArr :: Array Int -> Int -> Int -> Int
strFingerprintArr buf off bLen =
  let h0 = bLen .&. 0x7FFFFFFF
  in if bLen <= 0 then h0
     else
       let
         h1 = ((h0 * 31) + unsafeByteAt buf off) .&. 0x7FFFFFFF
         h2 = ((h1 * 31) + unsafeByteAt buf (off + bLen - 1)) .&. 0x7FFFFFFF
       in h2

-- | Linear zero-allocation flat-tape walker over an immutable `Tape`.
-- | Matches C++ simdjson::dom::parser walk_element() 100% bit-for-bit!
walkTapeStats :: Tape -> WalkStats
walkTapeStats (Tape t) = ST.run do
  let n = t.tapeLen
  let fLen = t.floatLen
  let tags = t.tapeTags
  let payloads = t.tapePayloads
  let floats = t.tapeFloats
  let i64s = t.tapeInt64s
  let src = t.source
  let sBuf = t.strBuf

  objRef <- STRef.new 0
  arrRef <- STRef.new 0
  keyRef <- STRef.new 0
  strRef <- STRef.new 0
  kbRef <- STRef.new 0
  sbRef <- STRef.new 0
  intRef <- STRef.new 0
  uintRef <- STRef.new 0
  tRef <- STRef.new 0
  fRef <- STRef.new 0
  nullRef <- STRef.new 0
  ihRef <- STRef.new 0
  shRef <- STRef.new 0
  fsumRef <- STRef.new 0.0
  faltRef <- STRef.new 0.0

  -- Dense 2x-unrolled sequential pass over `tapeFloats` (stored in exact document order;
  -- preserves exact left-to-right IEEE-754 addition order with zero parity branch).
  let fPairs = fLen `zshr` 1
  ST.for 0 fPairs \k -> do
    let fi = k `shl` 1
    let d0 = unsafeNumAt floats fi
    let d1 = unsafeNumAt floats (fi + 1)
    fs <- STRef.read fsumRef
    fa <- STRef.read faltRef
    _ <- STRef.write ((fs + d0) + d1) fsumRef
    void (STRef.write ((fa + d0) - d1) faltRef)
  if (fLen .&. 1) /= 0 then do
    let dLast = unsafeNumAt floats (fLen - 1)
    fs <- STRef.read fsumRef
    fa <- STRef.read faltRef
    _ <- STRef.write (fs + dLast) fsumRef
    void (STRef.write (fa + dLast) faltRef)
  else pure unit

  ST.for 0 n \i -> do
    let tw = unsafeByteAt tags i
    let tg = tw .&. 15
    -- Fast 1-branch bitmask skip for tagRoot(0), tagObjEnd(2), tagArrEnd(4), tagFloat(12).
    if ((1 `shl` tg) .&. 4117) /= 0 then
      pure unit
    else if tg == tagArrStart then do
      a <- STRef.read arrRef
      void (STRef.write (a + 1) arrRef)
    else if tg == tagKeySrc then do
      let bLen = tw `zshr` 4
      let off = unsafeByteAt payloads i
      k <- STRef.read keyRef
      kb <- STRef.read kbRef
      sh <- STRef.read shRef
      _ <- STRef.write (k + 1) keyRef
      _ <- STRef.write (kb + bLen) kbRef
      void (STRef.write ((sh + strFingerprintArr src off bLen) .&. 0x7FFFFFFF) shRef)
    else if tg == tagStrSrc then do
      let bLen = tw `zshr` 4
      let off = unsafeByteAt payloads i
      s <- STRef.read strRef
      sb <- STRef.read sbRef
      sh <- STRef.read shRef
      _ <- STRef.write (s + 1) strRef
      _ <- STRef.write (sb + bLen) sbRef
      void (STRef.write ((sh + strFingerprintArr src off bLen) .&. 0x7FFFFFFF) shRef)
    else if tg == tagObjStart then do
      o <- STRef.read objRef
      void (STRef.write (o + 1) objRef)
    else if tg == tagInt32 then do
      let v = unsafeByteAt payloads i
      let hi = if v < 0 then -1 else 0
      ic <- STRef.read intRef
      ih <- STRef.read ihRef
      _ <- STRef.write (ic + 1) intRef
      void (STRef.write (ih `xor` mixI64 v hi) ihRef)
    else if tg == tagKeyBuf then do
      let bLen = tw `zshr` 4
      let off = unsafeByteAt payloads i
      k <- STRef.read keyRef
      kb <- STRef.read kbRef
      sh <- STRef.read shRef
      _ <- STRef.write (k + 1) keyRef
      _ <- STRef.write (kb + bLen) kbRef
      void (STRef.write ((sh + strFingerprintArr sBuf off bLen) .&. 0x7FFFFFFF) shRef)
    else if tg == tagStrBuf then do
      let bLen = tw `zshr` 4
      let off = unsafeByteAt payloads i
      s <- STRef.read strRef
      sb <- STRef.read sbRef
      sh <- STRef.read shRef
      _ <- STRef.write (s + 1) strRef
      _ <- STRef.write (sb + bLen) sbRef
      void (STRef.write ((sh + strFingerprintArr sBuf off bLen) .&. 0x7FFFFFFF) shRef)
    else if tg == tagFalse then do
      fc <- STRef.read fRef
      void (STRef.write (fc + 1) fRef)
    else if tg == tagNull then do
      nc <- STRef.read nullRef
      void (STRef.write (nc + 1) nullRef)
    else if tg == tagTrue then do
      tc <- STRef.read tRef
      void (STRef.write (tc + 1) tRef)
    else if tg == tagInt64 then do
      let p = unsafeByteAt payloads i
      let lo = unsafeByteAt i64s p
      let hi = unsafeByteAt i64s (p + 1)
      ic <- STRef.read intRef
      ih <- STRef.read ihRef
      _ <- STRef.write (ic + 1) intRef
      void (STRef.write (ih `xor` mixI64 lo hi) ihRef)
    else if tg == tagUint64 then do
      let p = unsafeByteAt payloads i
      let lo = unsafeByteAt i64s p
      let hi = unsafeByteAt i64s (p + 1)
      uc <- STRef.read uintRef
      ih <- STRef.read ihRef
      _ <- STRef.write (uc + 1) uintRef
      void (STRef.write (ih `xor` mixI64 lo hi) ihRef)
    else
      pure unit

  objects <- STRef.read objRef
  arrays <- STRef.read arrRef
  keys <- STRef.read keyRef
  strings <- STRef.read strRef
  keyBytes <- STRef.read kbRef
  strBytes <- STRef.read sbRef
  ints <- STRef.read intRef
  uints <- STRef.read uintRef
  boolsTrue <- STRef.read tRef
  boolsFalse <- STRef.read fRef
  nulls <- STRef.read nullRef
  intXorHash <- STRef.read ihRef
  strHash <- STRef.read shRef
  floatSum <- STRef.read fsumRef
  floatAlt <- STRef.read faltRef
  pure
    { objects
    , arrays
    , keys
    , strings
    , keyBytes
    , strBytes
    , ints
    , uints
    , floats: fLen
    , boolsTrue
    , boolsFalse
    , nulls
    , intXorHash
    , strHash
    , floatSum
    , floatAlt
    }

-- | Zero-copy linear flat-tape walker directly over a reusable `TapeView r` in ST
-- | (no freeze/copy, mirrors C++ simdjson::dom::parser + walk_element apples-to-apples).
-- | Uses `ST.for` with a single `unsafePartial` scope so AOT backends prove slice BCE
-- | across `tapeTags`, `tapePayloads`, and `tapeFloats`.
walkTapeViewStats :: forall r. TapeView r -> ST r WalkStats
walkTapeViewStats (TapeView tv) = unsafePartial do
  let n = tv.tapeLen
  let fLen = tv.floatLen
  let tags = tv.tapeTags
  let payloads = tv.tapePayloads
  let floats = tv.tapeFloats
  let i64s = tv.tapeInt64s
  let src = tv.source
  let sBuf = tv.strBuf

  objRef <- STRef.new 0
  arrRef <- STRef.new 0
  keyRef <- STRef.new 0
  strRef <- STRef.new 0
  kbRef <- STRef.new 0
  sbRef <- STRef.new 0
  intRef <- STRef.new 0
  uintRef <- STRef.new 0
  tRef <- STRef.new 0
  fRef <- STRef.new 0
  nullRef <- STRef.new 0
  ihRef <- STRef.new 0
  shRef <- STRef.new 0
  fsumRef <- STRef.new 0.0
  faltRef <- STRef.new 0.0

  -- Dense 2x-unrolled sequential pass over `tapeFloats` (stored in exact document order;
  -- preserves exact left-to-right IEEE-754 addition order with zero parity branch).
  let fPairs = fLen `zshr` 1
  ST.for 0 fPairs \k -> do
    let fi = k `shl` 1
    d0 <- STArrayP.peek fi floats
    d1 <- STArrayP.peek (fi + 1) floats
    fs <- STRef.read fsumRef
    fa <- STRef.read faltRef
    _ <- STRef.write ((fs + d0) + d1) fsumRef
    void (STRef.write ((fa + d0) - d1) faltRef)
  if (fLen .&. 1) /= 0 then do
    dLast <- STArrayP.peek (fLen - 1) floats
    fs <- STRef.read fsumRef
    fa <- STRef.read faltRef
    _ <- STRef.write (fs + dLast) fsumRef
    void (STRef.write (fa + dLast) faltRef)
  else pure unit

  ST.for 0 n \i -> do
    tw <- STArrayP.peek i tags
    let tg = tw .&. 15
    -- Fast 1-branch bitmask skip for tagRoot(0), tagObjEnd(2), tagArrEnd(4), tagFloat(12).
    if ((1 `shl` tg) .&. 4117) /= 0 then
      pure unit
    else if tg == tagArrStart then do
      a <- STRef.read arrRef
      void (STRef.write (a + 1) arrRef)
    else if tg == tagKeySrc then do
      let bLen = tw `zshr` 4
      off <- STArrayP.peek i payloads
      k <- STRef.read keyRef
      kb <- STRef.read kbRef
      sh <- STRef.read shRef
      _ <- STRef.write (k + 1) keyRef
      _ <- STRef.write (kb + bLen) kbRef
      void (STRef.write ((sh + strFingerprintArr src off bLen) .&. 0x7FFFFFFF) shRef)
    else if tg == tagStrSrc then do
      let bLen = tw `zshr` 4
      off <- STArrayP.peek i payloads
      s <- STRef.read strRef
      sb <- STRef.read sbRef
      sh <- STRef.read shRef
      _ <- STRef.write (s + 1) strRef
      _ <- STRef.write (sb + bLen) sbRef
      void (STRef.write ((sh + strFingerprintArr src off bLen) .&. 0x7FFFFFFF) shRef)
    else if tg == tagObjStart then do
      o <- STRef.read objRef
      void (STRef.write (o + 1) objRef)
    else if tg == tagInt32 then do
      v <- STArrayP.peek i payloads
      let hi = if v < 0 then -1 else 0
      ic <- STRef.read intRef
      ih <- STRef.read ihRef
      _ <- STRef.write (ic + 1) intRef
      void (STRef.write (ih `xor` mixI64 v hi) ihRef)
    else if tg == tagKeyBuf then do
      let bLen = tw `zshr` 4
      off <- STArrayP.peek i payloads
      k <- STRef.read keyRef
      kb <- STRef.read kbRef
      sh <- STRef.read shRef
      let h0 = bLen .&. 0x7FFFFFFF
      h <-
        if bLen <= 0 then pure h0
        else do
          bFirst <- STArrayP.peek off sBuf
          bLast <- STArrayP.peek (off + bLen - 1) sBuf
          let h1 = ((h0 * 31) + bFirst) .&. 0x7FFFFFFF
          pure (((h1 * 31) + bLast) .&. 0x7FFFFFFF)
      _ <- STRef.write (k + 1) keyRef
      _ <- STRef.write (kb + bLen) kbRef
      void (STRef.write ((sh + h) .&. 0x7FFFFFFF) shRef)
    else if tg == tagStrBuf then do
      let bLen = tw `zshr` 4
      off <- STArrayP.peek i payloads
      s <- STRef.read strRef
      sb <- STRef.read sbRef
      sh <- STRef.read shRef
      let h0 = bLen .&. 0x7FFFFFFF
      h <-
        if bLen <= 0 then pure h0
        else do
          bFirst <- STArrayP.peek off sBuf
          bLast <- STArrayP.peek (off + bLen - 1) sBuf
          let h1 = ((h0 * 31) + bFirst) .&. 0x7FFFFFFF
          pure (((h1 * 31) + bLast) .&. 0x7FFFFFFF)
      _ <- STRef.write (s + 1) strRef
      _ <- STRef.write (sb + bLen) sbRef
      void (STRef.write ((sh + h) .&. 0x7FFFFFFF) shRef)
    else if tg == tagFalse then do
      fc <- STRef.read fRef
      void (STRef.write (fc + 1) fRef)
    else if tg == tagNull then do
      nc <- STRef.read nullRef
      void (STRef.write (nc + 1) nullRef)
    else if tg == tagTrue then do
      tc <- STRef.read tRef
      void (STRef.write (tc + 1) tRef)
    else if tg == tagInt64 then do
      p <- STArrayP.peek i payloads
      lo <- STArrayP.peek p i64s
      hi <- STArrayP.peek (p + 1) i64s
      ic <- STRef.read intRef
      ih <- STRef.read ihRef
      _ <- STRef.write (ic + 1) intRef
      void (STRef.write (ih `xor` mixI64 lo hi) ihRef)
    else if tg == tagUint64 then do
      p <- STArrayP.peek i payloads
      lo <- STArrayP.peek p i64s
      hi <- STArrayP.peek (p + 1) i64s
      uc <- STRef.read uintRef
      ih <- STRef.read ihRef
      _ <- STRef.write (uc + 1) uintRef
      void (STRef.write (ih `xor` mixI64 lo hi) ihRef)
    else
      pure unit

  objects <- STRef.read objRef
  arrays <- STRef.read arrRef
  keys <- STRef.read keyRef
  strings <- STRef.read strRef
  keyBytes <- STRef.read kbRef
  strBytes <- STRef.read sbRef
  ints <- STRef.read intRef
  uints <- STRef.read uintRef
  boolsTrue <- STRef.read tRef
  boolsFalse <- STRef.read fRef
  nulls <- STRef.read nullRef
  intXorHash <- STRef.read ihRef
  strHash <- STRef.read shRef
  floatSum <- STRef.read fsumRef
  floatAlt <- STRef.read faltRef
  pure
    { objects
    , arrays
    , keys
    , strings
    , keyBytes
    , strBytes
    , ints
    , uints
    , floats: fLen
    , boolsTrue
    , boolsFalse
    , nulls
    , intXorHash
    , strHash
    , floatSum
    , floatAlt
    }

fnvStep :: Int -> Int -> Int
fnvStep h v = mul32 (h `xor` v) 16777619

-- | Full byte-by-byte FNV-1a 32-bit hash over EVERY decoded key and string in the tape.
-- | Matches C++ walk_full_str_hash() 100% bit-for-bit!
walkTapeFullStrFnv :: Tape -> Int
walkTapeFullStrFnv (Tape t) = ST.run do
  let n = t.tapeLen
  let tags = t.tapeTags
  let payloads = t.tapePayloads
  let src = t.source
  let sBuf = t.strBuf
  -- FNV-1a 32-bit offset basis 2166136261u = -2128831035 as signed int32.
  fnvRef <- STRef.new (-2128831035)
  ST.for 0 n \i -> do
    let tw = unsafeByteAt tags i
    let tg = tw .&. 15
    if tg == tagKeySrc || tg == tagStrSrc then do
      let bLen = tw `zshr` 4
      let off = unsafeByteAt payloads i
      h0 <- STRef.read fnvRef
      _ <- STRef.write (fnvStep h0 bLen) fnvRef
      ST.for off (off + bLen) \j -> do
        h <- STRef.read fnvRef
        void (STRef.write (fnvStep h (unsafeByteAt src j)) fnvRef)
    else if tg == tagKeyBuf || tg == tagStrBuf then do
      let bLen = tw `zshr` 4
      let off = unsafeByteAt payloads i
      h0 <- STRef.read fnvRef
      _ <- STRef.write (fnvStep h0 bLen) fnvRef
      ST.for off (off + bLen) \j -> do
        h <- STRef.read fnvRef
        void (STRef.write (fnvStep h (unsafeByteAt sBuf j)) fnvRef)
    else
      pure unit
  STRef.read fnvRef

-- | Portable fixed-6 decimal float formatting matching C `printf("%.6f", x)` for finite
-- | numbers with |x| < 1e9 (handles negative numbers and zero padding cleanly).
formatFixed6 :: Number -> String
formatFixed6 x =
  if Number.isNaN x then "nan"
  else if not (Number.isFinite x) then if x < 0.0 then "-inf" else "inf"
  else
    let
      neg = x < 0.0
      ax = if neg then negate x else x
      -- Round to nearest micro-unit (half away from zero).
      whole = floor ax
      rem = ax - toNumber whole
      micros0 = floor ((rem * 1000000.0) + 0.5)
      carry = if micros0 >= 1000000 then 1 else 0
      w = whole + carry
      m = if carry == 1 then micros0 - 1000000 else micros0
      signStr = if neg && (w > 0 || m > 0) then "-" else ""
      pad6 =
        let
          d5 = m / 100000
          d4 = (m / 10000) `mod` 10
          d3 = (m / 1000) `mod` 10
          d2 = (m / 100) `mod` 10
          d1 = (m / 10) `mod` 10
          d0 = m `mod` 10
        in show d5 <> show d4 <> show d3 <> show d2 <> show d1 <> show d0
    in signStr <> show w <> "." <> pad6
