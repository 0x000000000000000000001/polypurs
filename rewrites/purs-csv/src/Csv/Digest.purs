module Csv.Digest
  ( adler32Update
  , adler32Bytes
  , fnv1a32Init
  , fnv1a32Step
  , fnv1a32Bytes
  , digestByteRecords
  , digestByteRecordsContent
  , recordViewDigestStep
  , digestStringRecords
  , hex32
  ) where

import Prelude

import Csv.Types (ByteRecord, RecordView, StringRecord)
import Csv.Utf8 (encodeUtf8)
import Data.Array as Array
import Data.Int.Bits ((.&.), (.^.), zshr)
import Partial.Unsafe (unsafePartial)

-- | Pure 32-bit FNV-1a using split 16-bit multiplication so intermediate values
-- | never exceed 2^31 - 1 across JS, Go, Rust, PHP, and Python.
fnv1a32Init :: Int
fnv1a32Init = -2128831035 -- 0x811C9DC5 signed 32-bit

-- | Multiply two 32-bit ints modulo 2^32 using only 16-bit safe halves
-- | (exact 32-bit wrapping multiplication on all backends without overflow).
mul32 :: Int -> Int -> Int
mul32 a b =
  let
    aLo = a .&. 0xFFFF
    aHi = (a `zshr` 16) .&. 0xFFFF
    bLo = b .&. 0xFFFF
    bHi = (b `zshr` 16) .&. 0xFFFF
    lo = aLo * bLo
    mid = ((aHi * bLo) + (aLo * bHi)) .&. 0xFFFF
    lo16 = lo .&. 0xFFFF
    carry = (lo `zshr` 16) .&. 0xFFFF
    hi16 = (mid + carry) .&. 0xFFFF
  in
    if hi16 >= 0x8000 then
      ((hi16 - 0x10000) * 65536) + lo16
    else
      (hi16 * 65536) + lo16

fnv1a32Step :: Int -> Int -> Int
fnv1a32Step h byte =
  let
    x = h .^. (byte .&. 0xFF)
  in
    mul32 x 16777619

fnv1a32Bytes :: Int -> Array Int -> Int
fnv1a32Bytes init bytes = go 0 init
  where
  len = Array.length bytes
  go i h =
    if i >= len then h
    else go (i + 1) (fnv1a32Step h (unsafePartial (Array.unsafeIndex bytes i)))

-- | Adler-32 checksum (exact unsigned 32-bit via 16-bit halves).
adler32Update :: { a :: Int, b :: Int } -> Array Int -> { a :: Int, b :: Int }
adler32Update st bytes = go 0 st.a st.b
  where
  len = Array.length bytes
  go i a b =
    if i >= len then { a, b }
    else
      let
        byte = unsafePartial (Array.unsafeIndex bytes i) .&. 0xFF
        a1 = (a + byte) `mod` 65521
        b1 = (b + a1) `mod` 65521
      in
        go (i + 1) a1 b1

adler32Bytes :: Array Int -> Int
adler32Bytes bytes =
  let
    r = adler32Update { a: 1, b: 0 } bytes
  in
    if r.b >= 0x8000 then
      ((r.b - 0x10000) * 65536) + r.a
    else
      (r.b * 65536) + r.a

hexDigit :: Int -> String
hexDigit d =
  case d of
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
    _ -> "f"

-- | Render a 32-bit Int as 8 lowercase hex characters (cross-backend exact).
hex32 :: Int -> String
hex32 n =
  hexDigit ((n `zshr` 28) .&. 0xF)
    <> hexDigit ((n `zshr` 24) .&. 0xF)
    <> hexDigit ((n `zshr` 20) .&. 0xF)
    <> hexDigit ((n `zshr` 16) .&. 0xF)
    <> hexDigit ((n `zshr` 12) .&. 0xF)
    <> hexDigit ((n `zshr` 8) .&. 0xF)
    <> hexDigit ((n `zshr` 4) .&. 0xF)
    <> hexDigit (n .&. 0xF)

-- | Deterministic structured digest of parsed `ByteRecord`s (encodes row count,
-- | field boundaries, and every byte so field boundary shifts never collide).
digestByteRecords :: Array ByteRecord -> String
digestByteRecords recs =
  let
    nRecs = Array.length recs

    hashSlice bytes s e h =
      if s >= e then h
      else hashSlice bytes (s + 1) e (fnv1a32Step h (unsafePartial (Array.unsafeIndex bytes s)))

    hashFields rec fi nF start h =
      if fi >= nF then h
      else
        let
          end = unsafePartial (Array.unsafeIndex rec.ends fi)
          flen = end - start
          h1 = fnv1a32Step (fnv1a32Step h 0x1F) (flen .&. 0xFF)
          h2 = fnv1a32Step h1 ((flen `zshr` 8) .&. 0xFF)
          h3 = hashSlice rec.bytes start end h2
        in
          hashFields rec (fi + 1) nF end h3

    go i h =
      if i >= nRecs then h
      else
        let
          rec = unsafePartial (Array.unsafeIndex recs i)
          nF = Array.length rec.ends
          h1 = fnv1a32Step (fnv1a32Step h 0x1E) (nF .&. 0xFF)
          h2 = hashFields rec 0 nF 0 h1
        in
          go (i + 1) h2
  in
    hex32 (go 0 (fnv1a32Step fnv1a32Init (nRecs .&. 0xFF)))

-- | Feed a single streamed `RecordView` into an FNV-1a 32-bit structured digest
-- | (encoding field count, every field length, and every decoded byte).
recordViewDigestStep :: Int -> RecordView -> Int
recordViewDigestStep initH view =
  let
    nf = view.numFields
    off = view.fieldOffset
    raw = view.rawBytes
    scratch = view.scratchBytes
    starts = view.fieldStarts
    lens = view.fieldLens

    hashSlice arr s e h =
      if s >= e then h
      else hashSlice arr (s + 1) e (fnv1a32Step h (unsafePartial (Array.unsafeIndex arr s)))

    go i h =
      if i >= nf then h
      else
        let
          fi = off + i
          s = unsafePartial (Array.unsafeIndex starts fi)
          flen = unsafePartial (Array.unsafeIndex lens fi)
          h1 = fnv1a32Step (fnv1a32Step h 0x1F) (flen .&. 0xFF)
          h2 = fnv1a32Step h1 ((flen `zshr` 8) .&. 0xFF)
          h3 =
            if flen <= 0 then h2
            else if s >= 0 then hashSlice raw s (s + flen) h2
            else
              let base = -(s + 1)
              in hashSlice scratch base (base + flen) h2
        in
          go (i + 1) h3
  in
    go 0 (fnv1a32Step (fnv1a32Step initH 0x1E) (nf .&. 0xFF))

-- | Streaming-compatible structured digest of `ByteRecord`s (mixes row count at
-- | the end so O(1)-memory streaming and batch digests are bit-for-bit identical).
digestByteRecordsContent :: Array ByteRecord -> String
digestByteRecordsContent recs =
  let
    nRecs = Array.length recs

    hashSlice bytes s e h =
      if s >= e then h
      else hashSlice bytes (s + 1) e (fnv1a32Step h (unsafePartial (Array.unsafeIndex bytes s)))

    hashFields rec fi nF start h =
      if fi >= nF then h
      else
        let
          end = unsafePartial (Array.unsafeIndex rec.ends fi)
          flen = end - start
          h1 = fnv1a32Step (fnv1a32Step h 0x1F) (flen .&. 0xFF)
          h2 = fnv1a32Step h1 ((flen `zshr` 8) .&. 0xFF)
          h3 = hashSlice rec.bytes start end h2
        in
          hashFields rec (fi + 1) nF end h3

    go i h =
      if i >= nRecs then h
      else
        let
          rec = unsafePartial (Array.unsafeIndex recs i)
          nF = Array.length rec.ends
          h1 = fnv1a32Step (fnv1a32Step h 0x1E) (nF .&. 0xFF)
          h2 = hashFields rec 0 nF 0 h1
        in
          go (i + 1) h2
  in
    hex32 (fnv1a32Step (go 0 fnv1a32Init) (nRecs .&. 0xFF))

-- | Deterministic structured digest of parsed `StringRecord`s.
digestStringRecords :: Array StringRecord -> String
digestStringRecords recs =
  let
    nRecs = Array.length recs

    hashFields row fi nF h =
      if fi >= nF then h
      else
        let
          bs = encodeUtf8 (unsafePartial (Array.unsafeIndex row fi))
          flen = Array.length bs
          h1 = fnv1a32Step (fnv1a32Step h 0x1F) (flen .&. 0xFF)
          h2 = fnv1a32Step h1 ((flen `zshr` 8) .&. 0xFF)
          h3 = fnv1a32Bytes h2 bs
        in
          hashFields row (fi + 1) nF h3

    go i h =
      if i >= nRecs then h
      else
        let
          row = unsafePartial (Array.unsafeIndex recs i)
          nF = Array.length row
          h1 = fnv1a32Step (fnv1a32Step h 0x1E) (nF .&. 0xFF)
          h2 = hashFields row 0 nF h1
        in
          go (i + 1) h2
  in
    hex32 (go 0 (fnv1a32Step fnv1a32Init (nRecs .&. 0xFF)))
