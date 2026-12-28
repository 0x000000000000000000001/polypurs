module Test.Main where

import Prelude

import Codec.Deflate
  ( BlockMode(..)
  , DeflateError(..)
  , adler32
  , adler32Update
  , compressGzip
  , compressGzipWith
  , compressZlib
  , compressZlibWith
  , crc32
  , crc32Slice
  , crc32Update
  , decompressGzip
  , decompressZlib
  , deflateRaw
  , deflateRawWith
  , inflateRaw
  , inflateRawFrom
  )
import Codec.Deflate.BitStream (BitWriter, finishBitWriter, newBitReader, newBitWriter, readBits, writeBits)
import Codec.Deflate.Huffman (HuffTreeKind(..), buildCodeLengths, buildDecodeTable, buildEncodeCodes, decodeSymbol, fixedDistCodes, fixedLitLenCodes, reverseBits)
import Codec.Deflate.Tables (codeLengthOrder, unsafeIdx)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..), isLeft)
import Data.Int.Bits ((.&.), (.|.), (.^.), shl, zshr)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Node.Process as Process

-- | Build deterministic byte array from a generator function.
genBytes :: Int -> (Int -> Int) -> Array Int
genBytes n f = STArray.run do
  arr <- STArray.new
  ST.for 0 n \i -> void (STArray.push ((f i) .&. 255) arr)
  pure arr

-- | Deterministic xorshift32 PRNG bytes (incompressible data).
prngBytes :: Int -> Int -> Array Int
prngBytes seed n = STArray.run do
  arr <- STArray.new
  sRef <- STRef.new (if seed == 0 then 246353424 else seed)
  ST.for 0 n \_ -> do
    x0 <- STRef.read sRef
    let x1 = x0 .^. (x0 `shl` 13)
    let x2 = x1 .^. (x1 `zshr` 17)
    let x3 = x2 .^. (x2 `shl` 5)
    void (STRef.write x3 sRef)
    void (STArray.push (x3 .&. 255) arr)
  pure arr

-- | Deterministic structured JSON-like repetitive payload for LZ77 + Dynamic Huffman tests.
structuredBytes :: Int -> Array Int
structuredBytes n =
  let
    -- Repeating JSON-like byte template:
    -- {"id":0000,"name":"item_alpha","tags":["deflate","zlib","gzip"],"ok":true}\n
    template =
      [ 123, 34, 105, 100, 34, 58, 48, 48, 48, 48, 44, 34, 110, 97, 109, 101
      , 34, 58, 34, 105, 116, 101, 109, 95, 97, 108, 112, 104, 97, 34, 44, 34
      , 116, 97, 103, 115, 34, 58, 91, 34, 100, 101, 102, 108, 97, 116, 101, 34
      , 44, 34, 122, 108, 105, 98, 34, 44, 34, 103, 122, 105, 112, 34, 93, 44
      , 34, 111, 107, 34, 58, 116, 114, 117, 101, 125, 10
      ]
    tLen = Array.length template
  in
    genBytes n \i ->
      let
        row = i / tLen
        col = i `mod` tLen
      in
        if col == 6 then 48 + ((row / 1000) `mod` 10)
        else if col == 7 then 48 + ((row / 100) `mod` 10)
        else if col == 8 then 48 + ((row / 10) `mod` 10)
        else if col == 9 then 48 + (row `mod` 10)
        else if col == 28 then 97 + (row `mod` 26)
        else unsafeIdx template col

-- | Concatenate two byte arrays efficiently.
concat2 :: Array Int -> Array Int -> Array Int
concat2 a b = STArray.run do
  out <- STArray.new
  let na = Array.length a
  let nb = Array.length b
  ST.for 0 na \i -> void (STArray.push (unsafeIdx a i) out)
  ST.for 0 nb \i -> void (STArray.push (unsafeIdx b i) out)
  pure out

-- | Fast byte-array equality check.
bytesEq :: Array Int -> Array Int -> Boolean
bytesEq a b =
  let
    na = Array.length a
    nb = Array.length b
  in
    if na /= nb then
      false
    else
      ST.run do
        okRef <- STRef.new true
        ST.for 0 na \i -> do
          ok <- STRef.read okRef
          if ok then
            if unsafeIdx a i /= unsafeIdx b i then
              void (STRef.write false okRef)
            else
              pure unit
          else
            pure unit
        STRef.read okRef

-- | Format a canonical signed 32-bit Int as 8 lowercase hex digits.
hex32 :: Int -> String
hex32 v =
  let
    digit d =
      if d == 0 then "0"
      else if d == 1 then "1"
      else if d == 2 then "2"
      else if d == 3 then "3"
      else if d == 4 then "4"
      else if d == 5 then "5"
      else if d == 6 then "6"
      else if d == 7 then "7"
      else if d == 8 then "8"
      else if d == 9 then "9"
      else if d == 10 then "a"
      else if d == 11 then "b"
      else if d == 12 then "c"
      else if d == 13 then "d"
      else if d == 14 then "e"
      else "f"
  in
    digit ((v `zshr` 28) .&. 15)
      <> digit ((v `zshr` 24) .&. 15)
      <> digit ((v `zshr` 20) .&. 15)
      <> digit ((v `zshr` 16) .&. 15)
      <> digit ((v `zshr` 12) .&. 15)
      <> digit ((v `zshr` 8) .&. 15)
      <> digit ((v `zshr` 4) .&. 15)
      <> digit (v .&. 15)

type TestState =
  { passed :: Ref Int
  , failed :: Ref Int
  , digest :: Ref Int
  }

newTestState :: Effect TestState
newTestState = do
  passed <- Ref.new 0
  failed <- Ref.new 0
  digest <- Ref.new 0
  pure { passed, failed, digest }

recordDigest :: TestState -> Array Int -> Effect Unit
recordDigest st bytes = do
  d <- Ref.read st.digest
  Ref.write (crc32Update d bytes) st.digest

check :: TestState -> String -> Boolean -> Effect Unit
check st name cond =
  if cond then
    void (Ref.modify (_ + 1) st.passed)
  else do
    void (Ref.modify (_ + 1) st.failed)
    log ("FAIL: " <> name)

checkEq :: forall a. Eq a => Show a => TestState -> String -> a -> a -> Effect Unit
checkEq st name expected actual =
  if expected == actual then
    void (Ref.modify (_ + 1) st.passed)
  else do
    void (Ref.modify (_ + 1) st.failed)
    log ("FAIL: " <> name <> " expected=" <> show expected <> " actual=" <> show actual)

-- | Verify round-trip for raw DEFLATE, zlib, and gzip, folding compressed output into digest.
checkRoundTripAll :: TestState -> String -> Array Int -> Int -> BlockMode -> Effect Unit
checkRoundTripAll st label input level mode = do
  let opts = { level, blockMode: mode }
  let rawC = deflateRawWith opts input
  recordDigest st rawC
  case inflateRaw rawC of
    Left err -> check st (label <> " raw inflate (" <> show err <> ")") false
    Right rawD -> check st (label <> " raw roundtrip") (bytesEq input rawD)

  let zlibC = compressZlibWith opts input
  recordDigest st zlibC
  case decompressZlib zlibC of
    Left err -> check st (label <> " zlib decompress (" <> show err <> ")") false
    Right zlibD -> check st (label <> " zlib roundtrip") (bytesEq input zlibD)

  let gzipC = compressGzipWith opts input
  recordDigest st gzipC
  case decompressGzip gzipC of
    Left err -> check st (label <> " gzip decompress (" <> show err <> ")") false
    Right gzipD -> check st (label <> " gzip roundtrip") (bytesEq input gzipD)

-- | Build a synthetic gzip member with FEXTRA, FNAME, FCOMMENT, and valid FHCRC.
buildRichGzipHeaderMember :: Array Int -> Array Int
buildRichGzipHeaderMember payload =
  let
    raw = deflateRaw 6 payload
    crc = crc32 payload
    sz = Array.length payload
    headerPrefix =
      [ 31, 139, 8
      , 30 -- FLG = FHCRC(2) | FEXTRA(4) | FNAME(8) | FCOMMENT(16) = 30
      , 1, 2, 3, 4 -- MTIME
      , 2 -- XFL
      , 3 -- OS = Unix
      , 4, 0, 65, 66, 67, 68 -- FEXTRA: XLEN=4, "ABCD"
      , 116, 101, 115, 116, 46, 116, 120, 116, 0 -- FNAME: "test.txt\0"
      , 112, 117, 114, 115, 45, 100, 101, 102, 108, 97, 116, 101, 0 -- FCOMMENT: "purs-deflate\0"
      ]
    hcrc = (crc32 headerPrefix) .&. 65535
  in
    STArray.run do
      out <- STArray.new
      let nh = Array.length headerPrefix
      ST.for 0 nh \i -> void (STArray.push (unsafeIdx headerPrefix i) out)
      void (STArray.push (hcrc .&. 255) out)
      void (STArray.push ((hcrc `zshr` 8) .&. 255) out)
      let nr = Array.length raw
      ST.for 0 nr \i -> void (STArray.push (unsafeIdx raw i) out)
      void (STArray.push (crc .&. 255) out)
      void (STArray.push ((crc `zshr` 8) .&. 255) out)
      void (STArray.push ((crc `zshr` 16) .&. 255) out)
      void (STArray.push ((crc `zshr` 24) .&. 255) out)
      void (STArray.push (sz .&. 255) out)
      void (STArray.push ((sz `zshr` 8) .&. 255) out)
      void (STArray.push ((sz `zshr` 16) .&. 255) out)
      void (STArray.push ((sz `zshr` 24) .&. 255) out)
      pure out

-- | Build a synthetic gzip member with empty FEXTRA, empty FNAME, empty FCOMMENT, and valid FHCRC.
buildEmptyFieldsGzipMember :: Array Int -> Array Int
buildEmptyFieldsGzipMember payload =
  let
    raw = deflateRaw 6 payload
    crc = crc32 payload
    sz = Array.length payload
    headerPrefix =
      [ 31, 139, 8
      , 30 -- FLG = FHCRC(2) | FEXTRA(4) | FNAME(8) | FCOMMENT(16)
      , 0, 0, 0, 0 -- MTIME
      , 0 -- XFL
      , 255 -- OS
      , 0, 0 -- FEXTRA: XLEN=0
      , 0 -- FNAME: ""
      , 0 -- FCOMMENT: ""
      ]
    hcrc = (crc32 headerPrefix) .&. 65535
  in
    STArray.run do
      out <- STArray.new
      let nh = Array.length headerPrefix
      ST.for 0 nh \i -> void (STArray.push (unsafeIdx headerPrefix i) out)
      void (STArray.push (hcrc .&. 255) out)
      void (STArray.push ((hcrc `zshr` 8) .&. 255) out)
      let nr = Array.length raw
      ST.for 0 nr \i -> void (STArray.push (unsafeIdx raw i) out)
      void (STArray.push (crc .&. 255) out)
      void (STArray.push ((crc `zshr` 8) .&. 255) out)
      void (STArray.push ((crc `zshr` 16) .&. 255) out)
      void (STArray.push ((crc `zshr` 24) .&. 255) out)
      void (STArray.push (sz .&. 255) out)
      void (STArray.push ((sz `zshr` 8) .&. 255) out)
      void (STArray.push ((sz `zshr` 16) .&. 255) out)
      void (STArray.push ((sz `zshr` 24) .&. 255) out)
      pure out

-- | Emit a dynamic Huffman block header (BFINAL=1, BTYPE=2) with raw precode lengths
-- | (length 19) and explicit RLE sequence ({ sym, extra }), then invoke a payload writer.
buildCustomDynamicBlock
  :: Int
  -> Int
  -> Array Int
  -> Array { sym :: Int, extra :: Int }
  -> (forall h. BitWriter h -> ST h Unit)
  -> Array Int
buildCustomDynamicBlock hlit hdist clLens rleItems writePayload = ST.run do
  w <- newBitWriter
  writeBits w 5 3 -- BFINAL=1, BTYPE=2 (0b101)
  writeBits w (hlit - 257) 5
  writeBits w (hdist - 1) 5
  writeBits w (19 - 4) 4 -- HCLEN=19
  ST.for 0 19 \i ->
    writeBits w (unsafeIdx clLens (unsafeIdx codeLengthOrder i)) 3
  let clEnc = buildEncodeCodes clLens
  let nRle = Array.length rleItems
  ST.for 0 nRle \i ->
    case Array.index rleItems i of
      Nothing -> pure unit
      Just item -> do
        writeBits w (unsafeIdx clEnc.codes item.sym) (unsafeIdx clEnc.lengths item.sym)
        if item.sym == 16 then writeBits w item.extra 2
        else if item.sym == 17 then writeBits w item.extra 3
        else if item.sym == 18 then writeBits w item.extra 7
        else pure unit
  writePayload w
  finishBitWriter w

-- | Encode a complete dynamic block from explicit literal/length and distance length arrays
-- | (lengths in 0..15) using a simple complete 16-symbol precode tree.
buildDynamicBlockFromLens
  :: Array Int
  -> Array Int
  -> (forall h. BitWriter h -> ST h Unit)
  -> Array Int
buildDynamicBlockFromLens litLens distLens writePayload =
  let
    hlit = Array.length litLens
    hdist = Array.length distLens
    -- Complete 16-symbol precode tree for lengths 0..15: all 16 symbols have length 4 (Kraft sum = 16/16 = 1).
    clLens =
      [ 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4
      , 0, 0, 0
      ]
    rleItems = STArray.run do
      arr <- STArray.new
      ST.for 0 hlit \i -> void (STArray.push { sym: unsafeIdx litLens i, extra: 0 } arr)
      ST.for 0 hdist \i -> void (STArray.push { sym: unsafeIdx distLens i, extra: 0 } arr)
      pure arr
  in
    buildCustomDynamicBlock hlit hdist clLens rleItems writePayload

-- | Slice array[0 .. len) deterministically.
takeBytes :: Int -> Array Int -> Array Int
takeBytes k arr = STArray.run do
  out <- STArray.new
  let hi = min k (Array.length arr)
  ST.for 0 hi \i -> void (STArray.push (unsafeIdx arr i) out)
  pure out

-- | Check Kraft sum and max length invariants for Package-Merge output.
verifyCodeLengths :: Array Int -> Array Int -> Int -> Boolean
verifyCodeLengths freqs lens maxBits = ST.run do
  let n = Array.length freqs
  okRef <- STRef.new true
  activeRef <- STRef.new 0
  kraftRef <- STRef.new 0
  let fullKraft = 1 `shl` maxBits
  ST.for 0 n \i -> do
    let f = unsafeIdx freqs i
    let l = unsafeIdx lens i
    if f > 0 then do
      a <- STRef.read activeRef
      void (STRef.write (a + 1) activeRef)
      if l < 1 || l > maxBits then
        void (STRef.write false okRef)
      else do
        k <- STRef.read kraftRef
        void (STRef.write (k + (1 `shl` (maxBits - l))) kraftRef)
    else if l /= 0 then
      void (STRef.write false okRef)
    else
      pure unit
  ok <- STRef.read okRef
  active <- STRef.read activeRef
  kraft <- STRef.read kraftRef
  pure (ok && (active < 2 || kraft == fullKraft))

main :: Effect Unit
main = do
  st <- newTestState

  -- 1. Checksum test vectors
  let bytes123456789 = [ 49, 50, 51, 52, 53, 54, 55, 56, 57 ]
  let bytesWikipedia = [ 87, 105, 107, 105, 112, 101, 100, 105, 97 ]
  checkEq st "crc32 empty" 0 (crc32 [])
  checkEq st "crc32 123456789" (-873187034) (crc32 bytes123456789)
  checkEq st "crc32 incremental" (crc32 bytes123456789)
    (crc32Update (crc32Update 0 [ 49, 50, 51, 52 ]) [ 53, 54, 55, 56, 57 ])
  checkEq st "crc32 slice" (crc32 [ 51, 52, 53 ]) (crc32Slice 0 bytes123456789 2 5)

  checkEq st "adler32 empty" 1 (adler32 [])
  checkEq st "adler32 123456789" 152961502 (adler32 bytes123456789)
  checkEq st "adler32 Wikipedia" 300286872 (adler32 bytesWikipedia)
  checkEq st "adler32 incremental" (adler32 bytesWikipedia)
    (adler32Update (adler32Update 1 [ 87, 105, 107, 105 ]) [ 112, 101, 100, 105, 97 ])
  -- Adler-32 over 6000 bytes of 0xFF (crosses both 2048 and 5552 boundaries without int32 overflow)
  -- Verified against Python/Node zlib: 0xa49759ea = -1533584918
  let ff6000 = genBytes 6000 \_ -> 255
  checkEq st "adler32 6000x0xFF" (-1533584918) (adler32 ff6000)

  -- 2. Bit reversal + Package-Merge + 2-level secondary Huffman table
  check st "reverseBits roundtrip 1..15" (ST.run do
    okRef <- STRef.new true
    ST.for 1 16 \bits -> do
      let v = (43690 .&. ((1 `shl` bits) - 1)) .|. 1
      let rr = reverseBits (reverseBits v bits) bits
      if rr /= v then void (STRef.write false okRef) else pure unit
    STRef.read okRef
  )

  let fibFreqs = [ 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610, 987, 1597, 2584, 4181 ]
  let fibLens7 = buildCodeLengths fibFreqs 19 7
  let fibLens15 = buildCodeLengths fibFreqs 19 15
  check st "package-merge fib maxBits=7 valid & complete" (verifyCodeLengths fibFreqs fibLens7 7)
  check st "package-merge fib maxBits=15 valid & complete" (verifyCodeLengths fibFreqs fibLens15 15)

  -- Force a 15-bit Huffman tree and verify 2-level primary(9) + secondary table decodes ALL 19 symbols
  let deepOk = case buildDecodeTable LitLenTree 9 fibLens15 0 19 of
        Left _ -> false
        Right tbl ->
          let
            enc = buildEncodeCodes fibLens15
            stream = ST.run do
              w <- newBitWriter
              ST.for 0 19 \sym ->
                writeBits w (unsafeIdx enc.codes sym) (unsafeIdx enc.lengths sym)
              finishBitWriter w
          in
            ST.run do
              r <- newBitReader stream 0
              okRef <- STRef.new true
              ST.for 0 19 \sym -> do
                res <- decodeSymbol r tbl
                case res of
                  Right got -> if got /= sym then void (STRef.write false okRef) else pure unit
                  Left _ -> void (STRef.write false okRef)
              STRef.read okRef
  check st "2-level Huffman secondary table decode (maxLen=15, primary=9)" deepOk

  -- 3. Empty & tiny edge cases across all block modes and levels
  checkEq st "empty raw auto canonical [3,0]" [ 3, 0 ] (deflateRaw 6 [])
  checkEq st "empty raw stored canonical [1,0,0,255,255]" [ 1, 0, 0, 255, 255 ] (deflateRaw 0 [])
  checkRoundTripAll st "empty-lvl0" [] 0 AutoBlock
  checkRoundTripAll st "empty-lvl6-auto" [] 6 AutoBlock
  checkRoundTripAll st "empty-lvl6-fixed" [] 6 ForceFixed
  checkRoundTripAll st "empty-lvl6-dynamic" [] 6 ForceDynamic

  checkRoundTripAll st "single-0x00" [ 0 ] 6 AutoBlock
  checkRoundTripAll st "single-0x2A-fixed" [ 42 ] 6 ForceFixed
  checkRoundTripAll st "single-0xFF-dynamic" [ 255 ] 6 ForceDynamic
  checkRoundTripAll st "single-0xFF-stored" [ 255 ] 0 ForceStored

  let helloBytes = [ 104, 101, 108, 108, 111, 32, 112, 117, 114, 115, 45, 100, 101, 102, 108, 97, 116, 101, 10 ]
  checkRoundTripAll st "hello-stored" helloBytes 0 ForceStored
  checkRoundTripAll st "hello-fixed" helloBytes 6 ForceFixed
  checkRoundTripAll st "hello-dynamic" helloBytes 6 ForceDynamic
  checkRoundTripAll st "hello-auto" helloBytes 6 AutoBlock

  -- 4. Overlapping LZ77 distance copies (dist=1, 2, 3, 5, 7)
  let rle1 = genBytes 4096 \_ -> 65 -- "AAAA..." (dist=1)
  let rle2 = genBytes 4096 \i -> if (i .&. 1) == 0 then 65 else 66 -- "ABAB..." (dist=2)
  let rle3 = genBytes 4096 \i -> 65 + (i `mod` 3) -- "ABCABC..." (dist=3)
  let rle7 = genBytes 4096 \i -> 65 + (i `mod` 7) -- period 7
  checkRoundTripAll st "overlap-dist1-auto" rle1 6 AutoBlock
  checkRoundTripAll st "overlap-dist1-fixed" rle1 6 ForceFixed
  checkRoundTripAll st "overlap-dist1-dynamic" rle1 6 ForceDynamic
  checkRoundTripAll st "overlap-dist2" rle2 6 AutoBlock
  checkRoundTripAll st "overlap-dist3" rle3 6 AutoBlock
  checkRoundTripAll st "overlap-dist7" rle7 6 AutoBlock
  -- Verify RLE actually compressed well (4096 bytes -> < 64 bytes)
  check st "overlap-dist1 compresses < 64 bytes" (Array.length (deflateRaw 6 rle1) < 64)
  check st "overlap-dist3 compresses < 64 bytes" (Array.length (deflateRaw 6 rle3) < 64)

  -- 5. All 256 byte values & exact 32 KiB / 64 KiB boundary sizes
  let all256 = genBytes 256 \i -> i
  checkRoundTripAll st "all256-dynamic" all256 6 ForceDynamic

  let b32767 = structuredBytes 32767
  let b32768 = structuredBytes 32768
  let b32769 = structuredBytes 32769
  let b65535 = structuredBytes 65535
  let b65536 = structuredBytes 65536
  let b65537 = structuredBytes 65537
  checkRoundTripAll st "boundary-32767" b32767 4 AutoBlock
  checkRoundTripAll st "boundary-32768" b32768 5 AutoBlock
  checkRoundTripAll st "boundary-32769" b32769 6 AutoBlock
  checkRoundTripAll st "boundary-65535-stored" b65535 0 ForceStored
  checkRoundTripAll st "boundary-65536-stored" b65536 0 ForceStored
  checkRoundTripAll st "boundary-65537-stored" b65537 0 ForceStored
  checkRoundTripAll st "boundary-65536-auto" b65536 6 AutoBlock
  checkRoundTripAll st "boundary-65537-auto" b65537 6 AutoBlock

  -- 6. All compression levels 0..6 on structured JSON-like payload (16 KiB)
  let corpus16k = structuredBytes 16384
  checkRoundTripAll st "corpus16k-lvl0" corpus16k 0 AutoBlock
  checkRoundTripAll st "corpus16k-lvl1" corpus16k 1 AutoBlock
  checkRoundTripAll st "corpus16k-lvl2" corpus16k 2 AutoBlock
  checkRoundTripAll st "corpus16k-lvl3" corpus16k 3 AutoBlock
  checkRoundTripAll st "corpus16k-lvl4" corpus16k 4 AutoBlock
  checkRoundTripAll st "corpus16k-lvl5" corpus16k 5 AutoBlock
  checkRoundTripAll st "corpus16k-lvl6" corpus16k 6 AutoBlock
  check st "corpus16k lvl6 compresses > 10x" (Array.length (deflateRaw 6 corpus16k) * 10 < 16384)

  -- 7. Incompressible PRNG data (256B, 4 KiB, 70 KiB crossing 65535 stored block limit)
  let rnd256 = prngBytes 12345 256
  let rnd4k = prngBytes 67890 4096
  let rnd70k = prngBytes 13579 70000
  checkRoundTripAll st "prng-256-auto" rnd256 6 AutoBlock
  checkRoundTripAll st "prng-256-dynamic" rnd256 6 ForceDynamic
  checkRoundTripAll st "prng-4k-auto" rnd4k 6 AutoBlock
  checkRoundTripAll st "prng-70k-auto" rnd70k 3 AutoBlock
  -- Auto mode should fall back to Stored for incompressible data (overhead <= 15 bytes for 70 KiB)
  check st "prng-70k auto stored fallback overhead <= 20B" (Array.length (deflateRaw 3 rnd70k) <= 70020)

  -- 8. Multi-block RLE crossing 65535 bytes (70000 identical bytes)
  let rle70k = genBytes 70000 \_ -> 88
  checkRoundTripAll st "rle-70k-lvl6" rle70k 6 AutoBlock
  check st "rle-70k compresses < 200 bytes" (Array.length (deflateRaw 6 rle70k) < 200)

  -- 9. Rich gzip header (FEXTRA + FNAME + FCOMMENT + FHCRC) & concatenated gzip members
  let richPayload = structuredBytes 1024
  let richGz = buildRichGzipHeaderMember richPayload
  recordDigest st richGz
  case decompressGzip richGz of
    Left err -> check st ("gzip rich header (" <> show err <> ")") false
    Right got -> check st "gzip rich header FEXTRA+FNAME+FCOMMENT+FHCRC" (bytesEq richPayload got)

  let m1 = compressGzip 6 helloBytes
  let m2 = compressGzip 0 [ 1, 2, 3, 4, 5 ]
  let m3 = compressGzip 6 []
  let concatGz = concat2 (concat2 m1 m2) m3
  case decompressGzip concatGz of
    Left err -> check st ("gzip concatenated members (" <> show err <> ")") false
    Right got -> check st "gzip concatenated 3 members" (bytesEq (concat2 helloBytes [ 1, 2, 3, 4, 5 ]) got)

  -- 10. Malformed stream rejection & RFC 1951/1952 adversarial conformance tests
  check st "reject empty raw stream" (isLeft (inflateRaw []))
  checkEq st "reject invalid btype=3" (Left (InvalidBlockType 3)) (inflateRaw [ 7 ])
  check st "reject stored LEN/NLEN mismatch" (isLeft (inflateRaw [ 1, 5, 0, 0, 0, 1, 2, 3, 4, 5 ]))
  check st "reject stored truncated payload" (isLeft (inflateRaw [ 1, 5, 0, 250, 255, 1, 2 ]))
  check st "reject truncated fixed stream" (isLeft (inflateRaw [ 3 ]))

  -- 10a. Public API inflateRawFrom / newBitReader startOffset bounds (prevents OOB panic)
  checkEq st "inflateRawFrom rejects negative startOffset"
    (Left (UnexpectedEOF "inflateRawFrom startOffset out of range: -1"))
    (inflateRawFrom [ 3, 0 ] (-1))
  checkEq st "inflateRawFrom rejects startOffset > len"
    (Left (UnexpectedEOF "inflateRawFrom startOffset out of range: 3"))
    (inflateRawFrom [ 3, 0 ] 3)
  checkEq st "inflateRawFrom at startOffset == len returns EOF"
    (Left (UnexpectedEOF "readBits"))
    (inflateRawFrom [ 3, 0 ] 2)
  checkEq st "inflateRawFrom valid non-zero startOffset"
    (Right { bytes: [], nextOffset: 4 })
    (inflateRawFrom [ 99, 88, 3, 0, 77 ] 2)
  checkEq st "newBitReader negative startOffset yields EOF safely"
    (Left (UnexpectedEOF "readBits"))
    (ST.run do
      r <- newBitReader [ 1, 2 ] (-1)
      readBits r 8)

  -- 10b. Fixed Huffman invalid literal/length symbols 286/287 and distance symbols 30/31 (kills M01, M02)
  let fixedSym286 = ST.run do
        w <- newBitWriter
        writeBits w 3 3 -- BFINAL=1, BTYPE=1
        writeBits w (unsafeIdx fixedLitLenCodes.codes 286) (unsafeIdx fixedLitLenCodes.lengths 286)
        writeBits w (unsafeIdx fixedLitLenCodes.codes 256) (unsafeIdx fixedLitLenCodes.lengths 256)
        finishBitWriter w
  let fixedSym287 = ST.run do
        w <- newBitWriter
        writeBits w 3 3
        writeBits w (unsafeIdx fixedLitLenCodes.codes 287) (unsafeIdx fixedLitLenCodes.lengths 287)
        writeBits w (unsafeIdx fixedLitLenCodes.codes 256) (unsafeIdx fixedLitLenCodes.lengths 256)
        finishBitWriter w
  let fixedDist30 = ST.run do
        w <- newBitWriter
        writeBits w 3 3
        writeBits w (unsafeIdx fixedLitLenCodes.codes 65) (unsafeIdx fixedLitLenCodes.lengths 65)
        writeBits w (unsafeIdx fixedLitLenCodes.codes 257) (unsafeIdx fixedLitLenCodes.lengths 257)
        writeBits w (unsafeIdx fixedDistCodes.codes 30) (unsafeIdx fixedDistCodes.lengths 30)
        writeBits w (unsafeIdx fixedLitLenCodes.codes 256) (unsafeIdx fixedLitLenCodes.lengths 256)
        finishBitWriter w
  let fixedDist31 = ST.run do
        w <- newBitWriter
        writeBits w 3 3
        writeBits w (unsafeIdx fixedLitLenCodes.codes 65) (unsafeIdx fixedLitLenCodes.lengths 65)
        writeBits w (unsafeIdx fixedLitLenCodes.codes 257) (unsafeIdx fixedLitLenCodes.lengths 257)
        writeBits w (unsafeIdx fixedDistCodes.codes 31) (unsafeIdx fixedDistCodes.lengths 31)
        writeBits w (unsafeIdx fixedLitLenCodes.codes 256) (unsafeIdx fixedLitLenCodes.lengths 256)
        finishBitWriter w
  checkEq st "reject fixed invalid lit/len symbol 286" (Left (InvalidSymbol 286)) (inflateRaw fixedSym286)
  checkEq st "reject fixed invalid lit/len symbol 287" (Left (InvalidSymbol 287)) (inflateRaw fixedSym287)
  checkEq st "reject fixed invalid distance symbol 30" (Left (InvalidDistance 30 0)) (inflateRaw fixedDist30)
  checkEq st "reject fixed invalid distance symbol 31" (Left (InvalidDistance 31 0)) (inflateRaw fixedDist31)

  -- 10c. Dynamic block header limits: HLIT > 286 rejected; HDIST=31/32 accepted per RFC 1951 / libdeflate
  -- Full-length HLIT=287 header (bfinal=1, btype=2, hlitRaw=30 -> 287, hdistRaw=0, hclenRaw=0 + padding)
  checkEq st "reject dynamic HLIT > 286"
    (Left (InvalidHuffmanTree "HLIT out of range: 287"))
    (inflateRaw [ 245, 0, 0, 0, 0, 0 ])

  -- Valid Dynamic blocks with HDIST=31 and HDIST=32 (distance codes 30/31 length 0 or unused)
  let litLensAAndEob = STArray.run do
        a <- STArray.new
        ST.for 0 257 \i -> void (STArray.push (if i == 65 || i == 256 then 1 else 0) a)
        pure a
  let litEncAAndEob = buildEncodeCodes litLensAAndEob
  let dynHdist31Zero = buildDynamicBlockFromLens litLensAAndEob (genBytes 31 \_ -> 0) \w -> do
        writeBits w (unsafeIdx litEncAAndEob.codes 65) (unsafeIdx litEncAAndEob.lengths 65)
        writeBits w (unsafeIdx litEncAAndEob.codes 256) (unsafeIdx litEncAAndEob.lengths 256)
  let dynHdist32Zero = buildDynamicBlockFromLens litLensAAndEob (genBytes 32 \_ -> 0) \w -> do
        writeBits w (unsafeIdx litEncAAndEob.codes 65) (unsafeIdx litEncAAndEob.lengths 65)
        writeBits w (unsafeIdx litEncAAndEob.codes 256) (unsafeIdx litEncAAndEob.lengths 256)
  let dynHdist32Unused30 = buildDynamicBlockFromLens litLensAAndEob (genBytes 32 \i -> if i == 30 then 1 else 0) \w -> do
        writeBits w (unsafeIdx litEncAAndEob.codes 65) (unsafeIdx litEncAAndEob.lengths 65)
        writeBits w (unsafeIdx litEncAAndEob.codes 256) (unsafeIdx litEncAAndEob.lengths 256)
  checkEq st "accept dynamic HDIST=31 (distLens all 0)" (Right [ 65 ]) (inflateRaw dynHdist31Zero)
  checkEq st "accept dynamic HDIST=32 (distLens all 0)" (Right [ 65 ]) (inflateRaw dynHdist32Zero)
  checkEq st "accept dynamic HDIST=32 (unused dist sym 30)" (Right [ 65 ]) (inflateRaw dynHdist32Unused30)

  -- Dynamic block with HDIST=31 that actually emits distance symbol 30 must still be rejected
  let litLensAMatch = STArray.run do
        a <- STArray.new
        ST.for 0 258 \i ->
          void (STArray.push (if i == 65 || i == 256 then 2 else if i == 257 then 1 else 0) a)
        pure a
  let litEncAMatch = buildEncodeCodes litLensAMatch
  let dynHdist31Used30 = buildDynamicBlockFromLens litLensAMatch (genBytes 31 \i -> if i == 30 then 1 else 0) \w -> do
        writeBits w (unsafeIdx litEncAMatch.codes 65) (unsafeIdx litEncAMatch.lengths 65)
        writeBits w (unsafeIdx litEncAMatch.codes 257) (unsafeIdx litEncAMatch.lengths 257)
        writeBits w 0 1 -- single-symbol dist tree: code 0 -> dSym 30
        writeBits w (unsafeIdx litEncAMatch.codes 256) (unsafeIdx litEncAMatch.lengths 256)
  checkEq st "reject dynamic HDIST=31 when dist sym 30 occurs in stream"
    (Left (InvalidDistance 30 0))
    (inflateRaw dynHdist31Used30)

  -- 10d. Dynamic missing EOB (litLens[256] == 0) (kills M03)
  let litLensNoEob = STArray.run do
        a <- STArray.new
        ST.for 0 257 \i -> void (STArray.push (if i == 65 || i == 66 then 1 else 0) a)
        pure a
  let dynMissingEob = buildDynamicBlockFromLens litLensNoEob [ 0 ] \w -> do
        writeBits w 0 16
        writeBits w 0 16
  checkEq st "reject dynamic missing EOB symbol 256"
    (Left (InvalidHuffmanTree "missing end-of-block symbol 256"))
    (inflateRaw dynMissingEob)

  -- 10e. Dynamic RLE code 16 at index 0, RLE 16/17/18 overflow, and RLE 16 crossing HLIT->HDIST (kills M04, M05)
  -- Precode tree with complete lengths for {0, 1, 2, 16, 17, 18}:
  -- len=2 for {0, 18} (2/4) + len=3 for {1, 2, 16, 17} (4/8) => Kraft sum = 1.0
  let rlePrecode =
        [ 2, 3, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
        , 3, 3, 2
        ]
  let dynRle16Idx0 = buildCustomDynamicBlock 257 1 rlePrecode
        [ { sym: 16, extra: 0 } ]
        (\w -> writeBits w 0 16)
  let dynRle16Overflow = buildCustomDynamicBlock 257 1 rlePrecode
        [ { sym: 18, extra: 138 - 11 }
        , { sym: 18, extra: 118 - 11 }
        , { sym: 1, extra: 0 }
        , { sym: 16, extra: 0 } -- idx=257 + 3 = 260 > 258
        ]
        (\w -> writeBits w 0 16)
  let dynRle17Overflow = buildCustomDynamicBlock 257 1 rlePrecode
        [ { sym: 18, extra: 138 - 11 }
        , { sym: 18, extra: 118 - 11 }
        , { sym: 17, extra: 0 } -- idx=256 + 3 = 259 > 258
        ]
        (\w -> writeBits w 0 16)
  let dynRle18Overflow = buildCustomDynamicBlock 257 1 rlePrecode
        [ { sym: 18, extra: 138 - 11 }
        , { sym: 18, extra: 118 - 11 }
        , { sym: 18, extra: 0 } -- idx=256 + 11 = 267 > 258
        ]
        (\w -> writeBits w 0 16)
  checkEq st "reject RLE code 16 at index 0"
    (Left (InvalidHuffmanTree "repeat code 16 at index 0"))
    (inflateRaw dynRle16Idx0)
  checkEq st "reject RLE code 16 overflow"
    (Left (InvalidHuffmanTree "repeat code 16 overflow"))
    (inflateRaw dynRle16Overflow)
  checkEq st "reject RLE code 17 overflow"
    (Left (InvalidHuffmanTree "repeat code 17 overflow"))
    (inflateRaw dynRle17Overflow)
  checkEq st "reject RLE code 18 overflow"
    (Left (InvalidHuffmanTree "repeat code 18 overflow"))
    (inflateRaw dynRle18Overflow)

  -- Positive RFC 1951 Section 3.2.7 test: RLE code 16 crossing HLIT (257) -> HDIST (4) boundary
  -- LitLen: sym 65, 66, 67, 256 all len 2 (Kraft=1); then RLE 16 rep=4 copies len 2 into distLens[0..3] (Kraft=1).
  let crossLitLens = STArray.run do
        a <- STArray.new
        ST.for 0 257 \i ->
          void (STArray.push (if i == 65 || i == 66 || i == 67 || i == 256 then 2 else 0) a)
        pure a
  let crossLitEnc = buildEncodeCodes crossLitLens
  let dynRle16CrossBoundary = buildCustomDynamicBlock 257 4 rlePrecode
        [ { sym: 18, extra: 65 - 11 } -- 0..64 = 0 (idx 65)
        , { sym: 2, extra: 0 } -- 65 = 2 (idx 66)
        , { sym: 2, extra: 0 } -- 66 = 2 (idx 67)
        , { sym: 2, extra: 0 } -- 67 = 2 (idx 68)
        , { sym: 18, extra: 138 - 11 } -- 68..205 = 0 (idx 206)
        , { sym: 18, extra: 50 - 11 } -- 206..255 = 0 (idx 256)
        , { sym: 2, extra: 0 } -- 256 (EOB) = 2 (idx 257)
        , { sym: 16, extra: 1 } -- repeat 2 x 4 -> distLens[0..3] = 2 (idx 261 == 257 + 4)
        ]
        \w -> do
          writeBits w (unsafeIdx crossLitEnc.codes 65) (unsafeIdx crossLitEnc.lengths 65)
          writeBits w (unsafeIdx crossLitEnc.codes 66) (unsafeIdx crossLitEnc.lengths 66)
          writeBits w (unsafeIdx crossLitEnc.codes 67) (unsafeIdx crossLitEnc.lengths 67)
          writeBits w (unsafeIdx crossLitEnc.codes 256) (unsafeIdx crossLitEnc.lengths 256)
  checkEq st "accept RLE code 16 crossing HLIT->HDIST boundary"
    (Right [ 65, 66, 67 ])
    (inflateRaw dynRle16CrossBoundary)

  -- 10f. Empty DistTree receiving a match & 1-symbol LitLenTree / DistTree unused code 1 + dist=32768 (kills M06)
  let dynEmptyDistMatch = buildDynamicBlockFromLens litLensAMatch [ 0 ] \w -> do
        writeBits w (unsafeIdx litEncAMatch.codes 65) (unsafeIdx litEncAMatch.lengths 65)
        writeBits w (unsafeIdx litEncAMatch.codes 257) (unsafeIdx litEncAMatch.lengths 257)
        writeBits w 0 8
  checkEq st "reject match on empty DistTree"
    (Left (InvalidHuffmanCode 0))
    (inflateRaw dynEmptyDistMatch)

  let litLensOnlyEob = STArray.run do
        a <- STArray.new
        ST.for 0 257 \i -> void (STArray.push (if i == 256 then 1 else 0) a)
        pure a
  let dynOneLitOk = buildDynamicBlockFromLens litLensOnlyEob [ 0 ] \w -> writeBits w 0 1
  let dynOneLitBad = buildDynamicBlockFromLens litLensOnlyEob [ 0 ] \w -> writeBits w 1 1
  checkEq st "accept 1-symbol LitLenTree code 0" (Right []) (inflateRaw dynOneLitOk)
  checkEq st "reject 1-symbol LitLenTree unused code 1"
    (Left (InvalidHuffmanCode 1))
    (inflateRaw dynOneLitBad)

  let dynOneDistBad = buildDynamicBlockFromLens litLensAMatch [ 1 ] \w -> do
        writeBits w (unsafeIdx litEncAMatch.codes 65) (unsafeIdx litEncAMatch.lengths 65)
        writeBits w (unsafeIdx litEncAMatch.codes 257) (unsafeIdx litEncAMatch.lengths 257)
        writeBits w 1 1 -- unused code 1 in 1-symbol DistTree
        writeBits w (unsafeIdx litEncAMatch.codes 256) (unsafeIdx litEncAMatch.lengths 256)
  checkEq st "reject 1-symbol DistTree unused code 1"
    (Left (InvalidHuffmanCode 1))
    (inflateRaw dynOneDistBad)

  -- Single-symbol DistTree at exact max distance 32768 (sym 29 + 13 extra bits = 8191)
  let base32k = genBytes 32768 \i -> (i * 7 + 13) .&. 255
  let singleDist32kStream = ST.run do
        w <- newBitWriter
        -- Block 1 (BFINAL=0, Stored, 32768 bytes)
        writeBits w 0 3
        writeBits w 0 5 -- align to byte
        writeBits w 32768 16
        writeBits w (32768 .^. 65535) 16
        ST.for 0 32768 \i -> writeBits w (unsafeIdx base32k i) 8
        -- Block 2 (BFINAL=1, Dynamic, 1-symbol DistTree with sym 29 = len 1)
        let l2 = STArray.run do
              a <- STArray.new
              ST.for 0 258 \i -> void (STArray.push (if i == 256 || i == 257 then 1 else 0) a)
              pure a
        let d2 = genBytes 30 \i -> if i == 29 then 1 else 0
        let b2 = buildDynamicBlockFromLens l2 d2 \bw -> do
              let enc2 = buildEncodeCodes l2
              writeBits bw (unsafeIdx enc2.codes 257) (unsafeIdx enc2.lengths 257) -- len = 3
              writeBits bw 0 1 -- dist sym 29 (base 24577)
              writeBits bw 8191 13 -- 24577 + 8191 = 32768
              writeBits bw (unsafeIdx enc2.codes 256) (unsafeIdx enc2.lengths 256) -- EOB
        let nb2 = Array.length b2
        ST.for 0 nb2 \i -> writeBits w (unsafeIdx b2 i) 8
        finishBitWriter w
  case inflateRaw singleDist32kStream of
    Left err -> check st ("1-symbol DistTree at dist=32768 (" <> show err <> ")") false
    Right got ->
      check st "1-symbol DistTree at dist=32768 decodes exact 32771 bytes"
        (Array.length got == 32771
          && unsafeIdx got 32768 == unsafeIdx base32k 0
          && unsafeIdx got 32769 == unsafeIdx base32k 1
          && unsafeIdx got 32770 == unsafeIdx base32k 2)

  -- 10g. 15-bit deep Huffman tree via inflateRaw across all 8 bit alignments + secondary-table EOF guards (kills M07, M08)
  -- Build a 20-symbol Fibonacci distribution (symbols 0..18 + EOB 256) forced to exact depth 15.
  let deepFreqs = STArray.run do
        a <- STArray.new
        ST.for 0 257 \_ -> void (STArray.push 0 a)
        let weights = [ 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610, 987, 1597, 2584, 4181 ]
        ST.for 0 19 \i -> void (STArray.poke i (unsafeIdx weights i) a)
        void (STArray.poke 256 6765 a)
        pure a
  let deepLitLens = buildCodeLengths deepFreqs 257 15
  let deepLitEnc = buildEncodeCodes deepLitLens
  -- Symbol 0 has lowest weight (1), so Package-Merge assigns it length 15 (> primaryBits=10).
  -- Symbol 256 has highest weight (6765), length 1; symbol 17 has length 3 (gcd(3,8)==1 covers all 8 bit alignments).
  checkEq st "deep Fibonacci tree symbol 0 has exact code length 15" 15 (unsafeIdx deepLitLens 0)
  check st "deep Fibonacci tree inflateRaw across all 8 bit alignments" (ST.run do
    okRef <- STRef.new true
    ST.for 0 8 \align -> do
      let stream = buildDynamicBlockFromLens deepLitLens [ 0 ] \w -> do
            ST.for 0 align \_ ->
              writeBits w (unsafeIdx deepLitEnc.codes 17) (unsafeIdx deepLitEnc.lengths 17)
            ST.for 0 19 \sym ->
              writeBits w (unsafeIdx deepLitEnc.codes sym) (unsafeIdx deepLitEnc.lengths sym)
            writeBits w (unsafeIdx deepLitEnc.codes 256) (unsafeIdx deepLitEnc.lengths 256)
      let expected = STArray.run do
            arr <- STArray.new
            ST.for 0 align \_ -> void (STArray.push 17 arr)
            ST.for 0 19 \sym -> void (STArray.push sym arr)
            pure arr
      case inflateRaw stream of
        Right got -> if not (bytesEq expected got) then void (STRef.write false okRef) else pure unit
        Left _ -> void (STRef.write false okRef)
    STRef.read okRef
  )
  -- Truncate final 15-bit symbol across all 8 alignments, verifying BOTH secondary-table EOF guards fire!
  let deepTruncRes = ST.run do
        allRejectedRef <- STRef.new true
        sawPrefixEofRef <- STRef.new false
        sawSecondaryEofRef <- STRef.new false
        ST.for 0 8 \align -> do
          -- Build stream containing dynamic header + `align` 3-bit symbols + one 15-bit symbol (no EOB)
          let withSym0 = buildDynamicBlockFromLens deepLitLens [ 0 ] \w -> do
                ST.for 0 align \_ ->
                  writeBits w (unsafeIdx deepLitEnc.codes 17) (unsafeIdx deepLitEnc.lengths 17)
                writeBits w (unsafeIdx deepLitEnc.codes 0) (unsafeIdx deepLitEnc.lengths 0)
          let fullLen = Array.length withSym0
          -- Drop 1 byte (leaves 8..14 bits of the 15-bit code -> triggers secondary or prefix EOF)
          -- and drop 2 bytes (leaves 0..6 bits -> triggers prefix or primary EOF)
          ST.for 1 3 \dropN -> do
            let cut = takeBytes (fullLen - dropN) withSym0
            case inflateRaw cut of
              Right _ -> void (STRef.write false allRejectedRef)
              Left (UnexpectedEOF "decodeSymbol secondary prefix") ->
                void (STRef.write true sawPrefixEofRef)
              Left (UnexpectedEOF "decodeSymbol secondary") ->
                void (STRef.write true sawSecondaryEofRef)
              Left _ -> pure unit
        allRej <- STRef.read allRejectedRef
        sawPre <- STRef.read sawPrefixEofRef
        sawSec <- STRef.read sawSecondaryEofRef
        pure { allRej, sawPre, sawSec }
  check st "deep 15-bit tree truncated streams all reject across 8 alignments" deepTruncRes.allRej
  check st "deep 15-bit tree hits secondary-prefix EOF guard (kills M07)" deepTruncRes.sawPre
  check st "deep 15-bit tree hits secondary-table EOF guard (kills M08)" deepTruncRes.sawSec

  -- 10h. buildDecodeTable range & slice validation (kills M09)
  check st "reject oversubscribed Huffman tree" (isLeft (buildDecodeTable LitLenTree 9 [ 1, 1, 1 ] 0 3))
  check st "reject incomplete Huffman tree maxLen=2" (isLeft (buildDecodeTable LitLenTree 9 [ 1, 2 ] 0 2))
  check st "reject incomplete precode tree maxLen=1" (isLeft (buildDecodeTable PrecodeTree 7 [ 1 ] 0 1))
  -- Complete Kraft-sum=1.0 trees exceeding maxAllowed (7 for PrecodeTree, 15 for LitLenTree/DistTree)
  -- plus exact error assertions so Kraft validation cannot mask missing range checks.
  checkEq st "reject PrecodeTree code length > 7"
    (Left (InvalidHuffmanTree "code length 8 out of range 0..7"))
    (map (const unit) (buildDecodeTable PrecodeTree 7 [ 1, 2, 3, 4, 5, 6, 7, 8, 8 ] 0 9))
  checkEq st "reject LitLenTree code length > 15"
    (Left (InvalidHuffmanTree "code length 16 out of range 0..15"))
    (map (const unit) (buildDecodeTable LitLenTree 9 [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 16 ] 0 17))
  checkEq st "reject DistTree code length > 15"
    (Left (InvalidHuffmanTree "code length 16 out of range 0..15"))
    (map (const unit) (buildDecodeTable DistTree 9 [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 16 ] 0 17))
  checkEq st "reject negative code length < 0"
    (Left (InvalidHuffmanTree "code length -1 out of range 0..15"))
    (map (const unit) (buildDecodeTable LitLenTree 9 [ -1, 1, 1 ] 0 3))
  checkEq st "reject buildDecodeTable negative offset"
    (Left (InvalidHuffmanTree "code lengths slice out of bounds"))
    (map (const unit) (buildDecodeTable LitLenTree 9 [ 1, 1 ] (-1) 2))
  checkEq st "reject buildDecodeTable out-of-bounds count"
    (Left (InvalidHuffmanTree "code lengths slice out of bounds"))
    (map (const unit) (buildDecodeTable LitLenTree 9 [ 1, 1 ] 1 2))

  -- Fixed block referencing distance > output length (sym 257 = 0000001 (7 bits), dist 0 = 00000 (5 bits))
  check st "reject invalid distance > outLen" (isLeft (inflateRaw [ 3, 2, 0 ]))

  -- 10i. Lazy matching effectiveness (kills M10) and exact dist=32768 + len=258 compression (kills M11)
  -- Construct a corpus where each group has a 4-byte greedy decoy [k,1,2,3] followed by a 5-byte
  -- lazy target [1,2,3,100+k,164+k] so greedy emits match(4)+2 literals while lazy emits 1 literal+match(5).
  let lazyCorpus = STArray.run do
        arr <- STArray.new
        ST.for 0 64 \k -> do
          -- Decoy (4-byte match for [k, 1, 2, 3])
          void (STArray.push k arr)
          void (STArray.push 1 arr)
          void (STArray.push 2 arr)
          void (STArray.push 3 arr)
          void (STArray.push 250 arr)
          -- Long match target ([1, 2, 3, 100+k, 164+k])
          void (STArray.push 251 arr)
          void (STArray.push 1 arr)
          void (STArray.push 2 arr)
          void (STArray.push 3 arr)
          void (STArray.push (100 + k) arr)
          void (STArray.push (164 + k) arr)
          void (STArray.push 252 arr)
          -- Trigger: [k, 1, 2, 3, 100+k, 164+k]
          void (STArray.push k arr)
          void (STArray.push 1 arr)
          void (STArray.push 2 arr)
          void (STArray.push 3 arr)
          void (STArray.push (100 + k) arr)
          void (STArray.push (164 + k) arr)
          void (STArray.push 253 arr)
        pure arr
  let lazyL3 = deflateRaw 3 lazyCorpus
  let lazyL6 = deflateRaw 6 lazyCorpus
  check st "lazy matching: level 6 strictly smaller than greedy level 3 on lazy corpus"
    (Array.length lazyL6 < Array.length lazyL3)
  check st "lazy matching: level 6 strictly smaller than greedy level 3 on corpus16k"
    (Array.length (deflateRaw 6 corpus16k) < Array.length (deflateRaw 3 corpus16k))
  case inflateRaw lazyL6 of
    Left err -> check st ("lazy corpus roundtrip (" <> show err <> ")") false
    Right got -> check st "lazy corpus roundtrip exact" (bytesEq lazyCorpus got)

  -- Exact dist=32768 + len=258 compression effectiveness & roundtrip (kills M11)
  let prefix258 = prngBytes 4242 258
  let mid32510 = prngBytes 9999 32510
  let dist32768Payload = concat2 (concat2 prefix258 mid32510) prefix258
  let inv258 = genBytes 258 \i -> (unsafeIdx prefix258 i) .^. 255
  let noMatchPayload = concat2 (concat2 prefix258 mid32510) inv258
  let compDist32768 = deflateRawWith { level: 6, blockMode: ForceFixed } dist32768Payload
  let compNoMatch = deflateRawWith { level: 6, blockMode: ForceFixed } noMatchPayload
  check st "exact dist=32768 + len=258 match compresses > 150B smaller than non-matching tail"
    (Array.length compDist32768 + 150 < Array.length compNoMatch)
  case inflateRaw compDist32768 of
    Left err -> check st ("exact dist=32768 + len=258 roundtrip (" <> show err <> ")") false
    Right got -> check st "exact dist=32768 + len=258 roundtrip exact" (bytesEq dist32768Payload got)
  let dist32769Payload = concat2 (concat2 prefix258 (concat2 mid32510 [ 0 ])) prefix258
  checkRoundTripAll st "dist-32769-edge" dist32769Payload 6 AutoBlock

  -- Zlib malformed streams
  check st "reject zlib too short" (isLeft (decompressZlib [ 120, 156, 3 ]))
  check st "reject zlib bad CM" (isLeft (decompressZlib [ 121, 155, 3, 0, 0, 0, 0, 1 ]))
  check st "reject zlib bad CINFO" (isLeft (decompressZlib [ 136, 156, 3, 0, 0, 0, 0, 1 ]))
  check st "reject zlib bad FCHECK" (isLeft (decompressZlib [ 120, 157, 3, 0, 0, 0, 0, 1 ]))
  check st "reject zlib FDICT set" (isLeft (decompressZlib [ 120, 187, 3, 0, 0, 0, 0, 1 ]))
  let validZlib = compressZlib 6 helloBytes
  let badZlibCrc = STArray.run do
        arr <- STArray.thaw validZlib
        let lastIdx = Array.length validZlib - 1
        void (STArray.poke lastIdx ((unsafeIdx validZlib lastIdx) .^. 1) arr)
        pure arr
  check st "reject zlib bad Adler-32" (isLeft (decompressZlib badZlibCrc))
  check st "reject zlib trailing garbage" (isLeft (decompressZlib (concat2 validZlib [ 0 ])))

  -- Gzip malformed & multi-member FHCRC tests (kills M12, M13, M14, M15)
  check st "reject gzip too short" (isLeft (decompressGzip [ 31, 139, 8, 0 ]))
  check st "reject gzip bad magic" (isLeft (decompressGzip (genBytes 20 \_ -> 0)))
  let validGz = compressGzip 6 helloBytes
  let badGzCm = STArray.run do
        arr <- STArray.thaw validGz
        void (STArray.poke 2 9 arr) -- CM != 8
        pure arr
  let badGzCrc = STArray.run do
        arr <- STArray.thaw validGz
        let idx = Array.length validGz - 5
        void (STArray.poke idx ((unsafeIdx validGz idx) .^. 1) arr)
        pure arr
  let badGzSize = STArray.run do
        arr <- STArray.thaw validGz
        let idx = Array.length validGz - 1
        void (STArray.poke idx ((unsafeIdx validGz idx) .^. 1) arr)
        pure arr
  let badGzFlg = STArray.run do
        arr <- STArray.thaw validGz
        void (STArray.poke 3 32 arr) -- reserved bit 5
        pure arr
  let badRichHcrc = STArray.run do
        arr <- STArray.thaw richGz
        -- FHCRC is right after headerPrefix (38 bytes), so byte 38
        void (STArray.poke 38 ((unsafeIdx richGz 38) .^. 1) arr)
        pure arr
  checkEq st "reject gzip CM != 8"
    (Left (InvalidHeader "gzip unsupported compression method: 9"))
    (decompressGzip badGzCm)
  check st "reject gzip bad CRC32" (isLeft (decompressGzip badGzCrc))
  check st "reject gzip bad ISIZE" (isLeft (decompressGzip badGzSize))
  check st "reject gzip reserved FLG bit" (isLeft (decompressGzip badGzFlg))
  check st "reject gzip bad FHCRC" (isLeft (decompressGzip badRichHcrc))
  check st "reject gzip trailing non-gzip garbage" (isLeft (decompressGzip (concat2 validGz [ 1, 2, 3 ])))

  -- 2nd concatenated gzip member FHCRC verification (valid + corrupted, kills M12)
  let concat2ndRich = concat2 m1 richGz
  case decompressGzip concat2ndRich of
    Left err -> check st ("gzip 2nd member FHCRC valid (" <> show err <> ")") false
    Right got -> check st "gzip 2nd member FHCRC valid" (bytesEq (concat2 helloBytes richPayload) got)
  let badConcat2ndRich = concat2 m1 badRichHcrc
  check st "reject gzip 2nd member corrupted FHCRC" (isLeft (decompressGzip badConcat2ndRich))

  -- 2nd concatenated gzip member with empty FEXTRA, FNAME, FCOMMENT + valid & corrupted FHCRC
  let emptyFieldsMember = buildEmptyFieldsGzipMember [ 10, 20, 30, 40 ]
  let concat2ndEmptyFields = concat2 m1 emptyFieldsMember
  case decompressGzip concat2ndEmptyFields of
    Left err -> check st ("gzip 2nd member empty fields + FHCRC (" <> show err <> ")") false
    Right got -> check st "gzip 2nd member empty FEXTRA/FNAME/FCOMMENT + FHCRC" (bytesEq (concat2 helloBytes [ 10, 20, 30, 40 ]) got)
  let badEmptyFieldsMember = STArray.run do
        arr <- STArray.thaw emptyFieldsMember
        -- headerPrefix is 14 bytes (10 + 2 + 1 + 1), FHCRC is at byte 14
        void (STArray.poke 14 ((unsafeIdx emptyFieldsMember 14) .^. 1) arr)
        pure arr
  check st "reject gzip 2nd member empty fields corrupted FHCRC" (isLeft (decompressGzip (concat2 m1 badEmptyFieldsMember)))

  -- Truncated FNAME (missing NUL), FCOMMENT (missing NUL), FEXTRA payload, and FHCRC (kills M14, M15)
  let truncFname = [ 31, 139, 8, 8, 0, 0, 0, 0, 0, 255, 65, 66, 67, 68, 69, 70, 71, 72 ]
  let truncFcomment = [ 31, 139, 8, 16, 0, 0, 0, 0, 0, 255, 65, 66, 67, 68, 69, 70, 71, 72 ]
  let truncFextra = [ 31, 139, 8, 4, 0, 0, 0, 0, 0, 255, 20, 0, 65, 66, 67, 68, 69, 70 ]
  let truncFhcrc = [ 31, 139, 8, 6, 0, 0, 0, 0, 0, 255, 5, 0, 65, 66, 67, 68, 69, 99 ]
  checkEq st "reject gzip FNAME missing NUL" (Left (UnexpectedEOF "gzip FNAME")) (decompressGzip truncFname)
  checkEq st "reject gzip FCOMMENT missing NUL" (Left (UnexpectedEOF "gzip FCOMMENT")) (decompressGzip truncFcomment)
  checkEq st "reject gzip FEXTRA truncated payload" (Left (UnexpectedEOF "gzip FEXTRA payload")) (decompressGzip truncFextra)
  checkEq st "reject gzip FHCRC truncated" (Left (UnexpectedEOF "gzip FHCRC")) (decompressGzip truncFhcrc)

  passed <- Ref.read st.passed
  failed <- Ref.read st.failed
  digest <- Ref.read st.digest
  log ("PASS=" <> show passed <> " FAIL=" <> show failed <> " DIGEST=" <> hex32 digest)
  when (failed > 0) (void (Process.exit' 1))
