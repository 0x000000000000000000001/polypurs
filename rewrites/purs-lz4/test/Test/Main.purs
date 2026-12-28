module Test.Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int.Bits (shl, xor, zshr, (.&.), (.|.))
import Data.LZ4 (BlockMaxSize(..), LZ4Error(..), compressBlock, compressBlockHC, compressBlockHCWithDict, compressBlockWithDict, compressFrame, compressFrameWith, decompressBlock, decompressBlockWithDict, decompressFrame, decompressFrameWithDict, decompressFrameWithLimit, defaultFrameOptions, inspectFrameHeader, lz4FrameMagic, prime32_1, xxh32, xxh32Slice)
import Data.LZ4.Bits (add32, bytesToHex, hexToBytes, mul32, pushU32LE, readU32LE, u32ToHex, unsafeByteAt)
import Data.LZ4.XXHash32 as XXH32
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Effect.Ref (Ref)
import Effect.Ref as Ref

-- | Convert ASCII string to array of byte values.
asciiBytes :: String -> Array Int
asciiBytes s = map (\c -> toCharCode c .&. 0xFF) (SCU.toCharArray s)

-- | Generate a byte array of length n using a deterministic 32-bit LCG PRNG.
genPrng :: Int -> Int -> Array Int
genPrng seed n = ST.run do
  out <- STArray.new
  sRef <- STRef.new seed
  ST.for 0 n \_ -> do
    s <- STRef.read sRef
    let s' = add32 (mul32 s 1664525) 1013904223
    _ <- STRef.write s' sRef
    _ <- STArray.push ((s' `zshr` 24) .&. 0xFF) out
    pure unit
  STArray.unsafeFreeze out

-- | Generate the classic xxHash32 sanity buffer (byteGen = PRIME32_1; buf[i] = byteGen >> 24; byteGen *= byteGen).
genXXHSanityOld :: Int -> Array Int
genXXHSanityOld n = ST.run do
  out <- STArray.new
  gRef <- STRef.new prime32_1
  ST.for 0 n \_ -> do
    g <- STRef.read gRef
    _ <- STArray.push ((g `zshr` 24) .&. 0xFF) out
    _ <- STRef.write (mul32 g g) gRef
    pure unit
  STArray.unsafeFreeze out

-- | Generate a repeating pattern of length n from a small cycle.
genRepeat :: Array Int -> Int -> Array Int
genRepeat pat n =
  let
    plen = Array.length pat
  in
    if plen == 0 then []
    else ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        _ <- STArray.push (unsafeByteAt pat (i `mod` plen)) out
        pure unit
      STArray.unsafeFreeze out

-- | Generate mixed semi-compressible data (runs, repeated blocks, random bursts).
genFuzzCase :: Int -> Int -> Int -> Array Int
genFuzzCase seed mode len = ST.run do
  out <- STArray.new
  sRef <- STRef.new seed
  ST.for 0 len \i -> do
    s <- STRef.read sRef
    let s' = add32 (mul32 s 1664525) 1013904223
    _ <- STRef.write s' sRef
    let r = (s' `zshr` 24) .&. 0xFF
    let
      b = case mode of
        0 -> r -- uniform incompressible random
        1 -> r .&. 0x03 -- tiny 4-symbol alphabet (dense matches)
        2 -> if (i .&. 15) < 12 then 65 + (i .&. 3) else r -- structured + noise
        3 -> if ((i `zshr` 5) .&. 1) == 0 then 0x5A else r -- alternating RLE and random
        _ -> (i * 17 + (i `zshr` 8)) .&. 0x1F -- long-distance periodic
    _ <- STArray.push b out
    pure unit
  STArray.unsafeFreeze out

type Runner =
  { passed :: Ref Int
  , failed :: Ref Int
  , digest :: Ref Int
  }

newRunner :: Effect Runner
newRunner = do
  passed <- Ref.new 0
  failed <- Ref.new 0
  digest <- Ref.new 0
  pure { passed, failed, digest }

check :: Runner -> String -> Boolean -> Effect Unit
check r name cond =
  if cond then do
    _ <- Ref.modify (_ + 1) r.passed
    pure unit
  else do
    _ <- Ref.modify (_ + 1) r.failed
    log ("FAIL: " <> name)

checkEq :: forall a. Eq a => Show a => Runner -> String -> a -> a -> Effect Unit
checkEq r name expected actual =
  if expected == actual then do
    _ <- Ref.modify (_ + 1) r.passed
    pure unit
  else do
    _ <- Ref.modify (_ + 1) r.failed
    log ("FAIL: " <> name <> " | expected=" <> show expected <> " actual=" <> show actual)

mixDigest :: Runner -> Int -> Effect Unit
mixDigest r v = do
  _ <- Ref.modify (\acc -> add32 (mul32 acc 16777619) v) r.digest
  pure unit

-- | 1. xxHash32 official test vectors + streaming & slice equivalence.
runXXHashTests :: Runner -> Effect Unit
runXXHashTests r = do
  let
    vecCheck label input seed expectedHex = do
      let h = xxh32 seed input
      checkEq r ("xxh32 " <> label) expectedHex (u32ToHex h)
      mixDigest r h

  -- Official string vectors (verified against /opt/homebrew/bin/lz4 C reference).
  vecCheck "empty seed=0" [] 0 "02cc5d05"
  vecCheck "empty seed=P1" [] prime32_1 "36b78ae7"
  vecCheck "'a' seed=0" (asciiBytes "a") 0 "550d7456"
  vecCheck "'a' seed=P1" (asciiBytes "a") prime32_1 "9e1633e4"
  vecCheck "'ab' seed=0" (asciiBytes "ab") 0 "4999fc53"
  vecCheck "'ab' seed=P1" (asciiBytes "ab") prime32_1 "973c608f"
  vecCheck "'abc' seed=0" (asciiBytes "abc") 0 "32d153ff"
  vecCheck "'abc' seed=P1" (asciiBytes "abc") prime32_1 "a1ae7709"
  vecCheck "'abcd' seed=0" (asciiBytes "abcd") 0 "a3643705"
  vecCheck "'abcd' seed=P1" (asciiBytes "abcd") prime32_1 "0a7e979c"
  vecCheck "'hello world' seed=0" (asciiBytes "hello world") 0 "cebb6622"
  vecCheck "'hello world' seed=P1" (asciiBytes "hello world") prime32_1 "04c83a2f"
  vecCheck "spammish seed=0" (asciiBytes "Nobody inspects the spammish repetition") 0 "e2293b2f"
  vecCheck "spammish seed=P1" (asciiBytes "Nobody inspects the spammish repetition") prime32_1 "c9e89e68"
  vecCheck "single 0x00 seed=0" [ 0 ] 0 "cf65b03e"
  vecCheck "single 0x00 seed=P1" [ 0 ] prime32_1 "b4545aa4"

  -- Sanity buffer vectors across stripe boundaries (0, 1, 4, 14, 15, 16, 17, 101, 222, 2243).
  let sanity = genXXHSanityOld 2243
  vecCheck "sanity[0] seed=0" (Array.slice 0 0 sanity) 0 "02cc5d05"
  vecCheck "sanity[1] seed=0" (Array.slice 0 1 sanity) 0 "b85cbee5"
  vecCheck "sanity[1] seed=P1" (Array.slice 0 1 sanity) prime32_1 "d5845d64"
  vecCheck "sanity[4] seed=0" (Array.slice 0 4 sanity) 0 "62730640"
  vecCheck "sanity[4] seed=P1" (Array.slice 0 4 sanity) prime32_1 "969fc498"
  vecCheck "sanity[14] seed=0" (Array.slice 0 14 sanity) 0 "e5aa0ab4"
  vecCheck "sanity[14] seed=P1" (Array.slice 0 14 sanity) prime32_1 "4481951d"
  vecCheck "sanity[15] seed=0" (Array.slice 0 15 sanity) 0 "16524340"
  vecCheck "sanity[15] seed=P1" (Array.slice 0 15 sanity) prime32_1 "bded3172"
  vecCheck "sanity[16] seed=0" (Array.slice 0 16 sanity) 0 "a67a94d9"
  vecCheck "sanity[16] seed=P1" (Array.slice 0 16 sanity) prime32_1 "65cccc3d"
  vecCheck "sanity[17] seed=0" (Array.slice 0 17 sanity) 0 "c23b989a"
  vecCheck "sanity[17] seed=P1" (Array.slice 0 17 sanity) prime32_1 "d4a6c5ec"
  vecCheck "sanity[101] seed=0" (Array.slice 0 101 sanity) 0 "1f1aa412"
  vecCheck "sanity[101] seed=P1" (Array.slice 0 101 sanity) prime32_1 "498ec8e2"
  vecCheck "sanity[222] seed=0" (Array.slice 0 222 sanity) 0 "c8070816"
  vecCheck "sanity[222] seed=P1" (Array.slice 0 222 sanity) prime32_1 "f3cfc852"
  vecCheck "sanity[2243] seed=0" sanity 0 "0868e626"
  vecCheck "sanity[2243] seed=P1" sanity prime32_1 "d5f1d8f0"

  -- Streaming XXH32 equivalence across chunk sizes 1, 3, 7, 15, 16, 17, 63, 100.
  let
    streamHash seed bytes chunkSize = ST.run do
      st <- XXH32.newState seed
      let n = Array.length bytes
      pRef <- STRef.new 0
      ST.while ((_ < n) <$> STRef.read pRef) do
        p <- STRef.read pRef
        let step = min chunkSize (n - p)
        XXH32.updateSlice st bytes p step
        _ <- STRef.write (p + step) pRef
        pure unit
      XXH32.digest st

  let expected2243 = xxh32 prime32_1 sanity
  let chunkSizes = [ 1, 3, 7, 15, 16, 17, 31, 63, 100, 2243 ]
  let
    testChunks idx = case Array.index chunkSizes idx of
      Nothing -> pure unit
      Just cs -> do
        checkEq r ("xxh32 stream chunk=" <> show cs) (u32ToHex expected2243) (u32ToHex (streamHash prime32_1 sanity cs))
        testChunks (idx + 1)
  testChunks 0

  -- Slice equivalence + zero/negative len guards.
  checkEq r "xxh32Slice[37..237]" (u32ToHex (xxh32 0 (Array.slice 37 237 sanity))) (u32ToHex (xxh32Slice 0 sanity 37 200))
  checkEq r "xxh32Slice len=0 seed=0" (u32ToHex (xxh32 0 [])) (u32ToHex (xxh32Slice 0 sanity 5 0))
  checkEq r "xxh32Slice len=-1 seed=0" (u32ToHex (xxh32 0 [])) (u32ToHex (xxh32Slice 0 sanity 5 (-1)))
  checkEq r "xxh32Slice len=-99 seed=P1" (u32ToHex (xxh32 prime32_1 [])) (u32ToHex (xxh32Slice prime32_1 sanity 0 (-99)))

  -- Streaming updateSTSlice across unaligned chunk sizes (exercises ms > 0 branch directly!).
  let
    streamHashST seed bytes chunkSize = ST.run do
      st <- XXH32.newState seed
      buf <- STArray.new
      -- Prepend 13 sentinel bytes to also verify non-zero offset handling in updateSTSlice.
      ST.for 0 13 \_ -> do
        _ <- STArray.push 0xEE buf
        pure unit
      let n = Array.length bytes
      ST.for 0 n \i -> do
        _ <- STArray.push (unsafeByteAt bytes i) buf
        pure unit
      pRef <- STRef.new 0
      ST.while ((_ < n) <$> STRef.read pRef) do
        p <- STRef.read pRef
        let step = min chunkSize (n - p)
        XXH32.updateSTSlice st buf (13 + p) step
        _ <- STRef.write (p + step) pRef
        pure unit
      XXH32.digest st

  let stChunkSizes = [ 1, 3, 5, 7, 11, 15, 16, 17, 20, 31, 63 ]
  let
    testSTChunks idx = case Array.index stChunkSizes idx of
      Nothing -> pure unit
      Just cs -> do
        checkEq r ("xxh32 updateSTSlice chunk=" <> show cs) (u32ToHex expected2243) (u32ToHex (streamHashST prime32_1 sanity cs))
        testSTChunks (idx + 1)
  testSTChunks 0

  -- Mid-stream digest must not mutate state across partial-stripe updates (11 + 23 = 34 bytes).
  let
    midStreamPair = ST.run do
      st <- XXH32.newState (-2147483648)
      buf <- STArray.new
      ST.for 0 34 \i -> do
        _ <- STArray.push (unsafeByteAt sanity i) buf
        pure unit
      XXH32.updateSTSlice st buf 0 11
      d1 <- XXH32.digest st
      XXH32.updateSTSlice st buf 11 23
      d2 <- XXH32.digest st
      pure { d1, d2 }
  checkEq r "xxh32 mid-stream digest 11B" (u32ToHex (xxh32 (-2147483648) (Array.slice 0 11 sanity))) (u32ToHex midStreamPair.d1)
  checkEq r "xxh32 mid-stream digest 34B" (u32ToHex (xxh32 (-2147483648) (Array.slice 0 34 sanity))) (u32ToHex midStreamPair.d2)

  -- Extreme seeds & mul32 corner cases.
  checkEq r "xxh32 seed=-1 stream" (u32ToHex (xxh32 (-1) sanity)) (u32ToHex (streamHash (-1) sanity 11))
  checkEq r "xxh32 seed=2147483647 stream" (u32ToHex (xxh32 2147483647 sanity)) (u32ToHex (streamHash 2147483647 sanity 7))
  checkEq r "mul32 INT_MAX*INT_MAX" 1 (mul32 2147483647 2147483647)
  checkEq r "mul32 INT_MIN*INT_MIN" 0 (mul32 (-2147483648) (-2147483648))
  checkEq r "mul32 (-1)*(-1)" 1 (mul32 (-1) (-1))
  checkEq r "mul32 65536*65536" 0 (mul32 65536 65536)
  checkEq r "mul32 65535*65535" (-131071) (mul32 65535 65535)

  -- Hex roundtrip & edge cases.
  let hexSample = bytesToHex [ 0x00, 0x04, 0x22, 0x4D, 0x18, 0xFF ]
  checkEq r "bytesToHex" "0004224d18ff" hexSample
  checkEq r "hexToBytes" (Just [ 0x00, 0x04, 0x22, 0x4D, 0x18, 0xFF ]) (hexToBytes hexSample)
  checkEq r "hexToBytes empty" (Just []) (hexToBytes "")
  checkEq r "hexToBytes mixed case" (Just [ 0xAB, 0xCD, 0x09 ]) (hexToBytes "AbCd09")
  checkEq r "hexToBytes odd" Nothing (hexToBytes "abc")
  checkEq r "hexToBytes invalid" Nothing (hexToBytes "zz")
  checkEq r "hexToBytes nul" Nothing (hexToBytes "0\x00")

-- | 2. LZ4 Block format tests (fast, HC, dict, overlapping matches, boundaries, corrupt inputs).
runBlockTests :: Runner -> Effect Unit
runBlockTests r = do
  let
    roundtripBlock label input = do
      let comp = compressBlock input
      let dec = decompressBlock (Array.length input + 64) comp
      checkEq r ("block fast " <> label) (Right input) dec
      mixDigest r (xxh32 0 comp)

    roundtripBlockHC label level input = do
      let comp = compressBlockHC level input
      let dec = decompressBlock (Array.length input + 64) comp
      checkEq r ("block hc" <> show level <> " " <> label) (Right input) dec
      mixDigest r (xxh32 0 comp)

  -- Empty and exact sizes 1..32.
  let
    testSmall n
      | n > 32 = pure unit
      | otherwise = do
          let dataRep = genRepeat [ 65, 66, 67 ] n
          let dataRnd = genPrng (1000 + n) n
          roundtripBlock ("small-rep-" <> show n) dataRep
          roundtripBlock ("small-rnd-" <> show n) dataRnd
          when (n <= 16 || n == 32) do
            roundtripBlockHC ("small-rep-" <> show n) 9 dataRep
          testSmall (n + 1)
  testSmall 0

  -- Overlapping RLE and small-offset match patterns (offset = 1, 2, 3, 4, 7, 15, 16, 17, 255).
  let rle1 = genRepeat [ 0x41 ] 1000
  let compRle1 = compressBlock rle1
  check r "block rle1 compresses tightly (< 30 bytes for 1000 A's)" (Array.length compRle1 < 30)
  checkEq r "block rle1 roundtrip" (Right rle1) (decompressBlock 2000 compRle1)

  let
    overlapPatterns =
      [ { name: "off2", pat: [ 1, 2 ] }
      , { name: "off3", pat: [ 1, 2, 3 ] }
      , { name: "off4", pat: [ 10, 20, 30, 40 ] }
      , { name: "off7", pat: [ 1, 2, 3, 4, 5, 6, 7 ] }
      , { name: "off15", pat: genPrng 77 15 }
      , { name: "off16", pat: genPrng 88 16 }
      , { name: "off17", pat: genPrng 99 17 }
      , { name: "off255", pat: genPrng 255 255 }
      ]
    runOverlaps idx = case Array.index overlapPatterns idx of
      Nothing -> pure unit
      Just p -> do
        let payload = genRepeat p.pat 2048
        roundtripBlock ("overlap-" <> p.name) payload
        roundtripBlockHC ("overlap-" <> p.name) 6 payload
        runOverlaps (idx + 1)
  runOverlaps 0

  -- Extended length boundaries: literal lengths 14, 15, 16, 269, 270, 271, 525, 1000.
  let
    extLitSizes = [ 14, 15, 16, 269, 270, 271, 524, 525, 526, 1000 ]
    runExtLit idx = case Array.index extLitSizes idx of
      Nothing -> pure unit
      Just sz -> do
        -- Incompressible prefix of exact length sz followed by compressible tail.
        let payload = genPrng (5000 + sz) sz <> genRepeat [ 0x77 ] 64
        roundtripBlock ("extlit-" <> show sz) payload
        roundtripBlockHC ("extlit-" <> show sz) 6 payload
        runExtLit (idx + 1)
  runExtLit 0

  -- Extended match lengths: 18, 19, 20, 273, 274, 275, 600.
  let
    extMatchSizes = [ 18, 19, 20, 273, 274, 275, 600 ]
    runExtMatch idx = case Array.index extMatchSizes idx of
      Nothing -> pure unit
      Just sz -> do
        let payload = [ 0x33 ] <> genRepeat [ 0x33 ] sz <> [ 1, 2, 3, 4, 5, 6, 7, 8 ]
        roundtripBlock ("extmatch-" <> show sz) payload
        runExtMatch (idx + 1)
  runExtMatch 0

  -- Window boundary test: match at exact distance 65535 vs out-of-window 65536.
  let needle = asciiBytes "WINDOW_BOUNDARY_NEEDLE_65535!!"
  let filler65505 = genPrng 4242 (65535 - Array.length needle)
  let atMaxDist = needle <> filler65505 <> needle <> asciiBytes "TRAIL56789"
  roundtripBlock "window-65535" atMaxDist
  let beyondDist = needle <> filler65505 <> [ 0xEE, 0xDD ] <> needle <> asciiBytes "TRAIL56789"
  roundtripBlock "window-65537" beyondDist

  -- LZ4-HC beats or equals fast mode on structured text with suboptimal short matches.
  let structured = genRepeat (asciiBytes "alpha_beta_gamma_delta_epsilon_0123456789_alpha_beta_gamma_XYZ_") 12000
  let fastComp = compressBlock structured
  let hcComp = compressBlockHC 9 structured
  checkEq r "hc9 structured roundtrip" (Right structured) (decompressBlock 13000 hcComp)
  check r "hc9 compresses at least as well as fast" (Array.length hcComp <= Array.length fastComp)

  -- LZ4-HC lazy matching staircase test: each query has a 4-byte decoy at ip and a 6-byte match at ip + 1.
  -- Greedy HC takes the 4-byte decoy and emits 4 literals (7 bytes/query); lazy HC skips 1 literal and takes
  -- the 6-byte match (5 bytes/query), saving ~60 bytes across 30 distinct staircases!
  let
    lazyStaircase = ST.run do
      out <- STArray.new
      -- Dictionary section: 30 distinct (4-byte decoy + sep + 6-byte longer target + sep).
      ST.for 0 30 \i -> do
        let a = 1 + i
        let b = 40 + i
        let c = 80 + i
        let d = 120 + i
        let e = 160 + i
        let f = 200 + i
        let g = 225 + i
        -- Decoy [a, b, c, d]
        _ <- STArray.push a out
        _ <- STArray.push b out
        _ <- STArray.push c out
        _ <- STArray.push d out
        _ <- STArray.push (i `xor` 0xAA) out
        _ <- STArray.push (i `xor` 0x55) out
        -- Longer target [b, c, d, e, f, g]
        _ <- STArray.push b out
        _ <- STArray.push c out
        _ <- STArray.push d out
        _ <- STArray.push e out
        _ <- STArray.push f out
        _ <- STArray.push g out
        _ <- STArray.push (i `xor` 0xCC) out
        _ <- STArray.push (i `xor` 0x33) out
        pure unit
      -- Query section: 30 staircases [a, b, c, d, e, f, g, sep].
      ST.for 0 30 \i -> do
        let a = 1 + i
        let b = 40 + i
        let c = 80 + i
        let d = 120 + i
        let e = 160 + i
        let f = 200 + i
        let g = 225 + i
        _ <- STArray.push a out
        _ <- STArray.push b out
        _ <- STArray.push c out
        _ <- STArray.push d out
        _ <- STArray.push e out
        _ <- STArray.push f out
        _ <- STArray.push g out
        _ <- STArray.push (i `xor` 0x99) out
        pure unit
      -- Trailing literals
      ST.for 0 16 \i -> do
        _ <- STArray.push (240 + (i .&. 15)) out
        pure unit
      STArray.unsafeFreeze out
  let hcLazyComp = compressBlockHC 9 lazyStaircase
  checkEq r "hc9 lazy staircase roundtrip" (Right lazyStaircase) (decompressBlock 2048 hcLazyComp)
  -- Prefix is 420 bytes (largely incompressible), 30 queries * 5B (lazy) vs * 7B (greedy) + 16B tail:
  -- Lazy produces ~591 bytes; greedy without lazy matching produces ~647 bytes.
  check r "hc9 lazy matching beats greedy staircase (< 615 bytes)" (Array.length hcLazyComp < 615)

  -- HC level extremes (-1, 0, 1, 2, 3, 12, 15) roundtrip cleanly.
  let
    hcLevels = [ -1, 0, 1, 2, 3, 12, 15 ]
    testHCLevels idx = case Array.index hcLevels idx of
      Nothing -> pure unit
      Just lvl -> do
        let c = compressBlockHC lvl lazyStaircase
        checkEq r ("hc level=" <> show lvl) (Right lazyStaircase) (decompressBlock 2048 c)
        testHCLevels (idx + 1)
  testHCLevels 0

  -- Non-byte Int arrays (values > 255 and < 0) produce byte-masked identical output.
  let
    normPayload = asciiBytes "NON_BYTE_INT_MASK_TEST_0123456789_NON_BYTE_INT_MASK_TEST_TAIL!"
    shiftedPayload = Array.mapWithIndex (\i b -> if (i .&. 1) == 0 then b + 256 else b - 256) normPayload
  checkEq r "non-byte Int compressBlock matches masked" (compressBlock normPayload) (compressBlock shiftedPayload)
  checkEq r "non-byte Int compressBlockHC matches masked" (compressBlockHC 9 normPayload) (compressBlockHC 9 shiftedPayload)
  checkEq r "non-byte Int compressFrame matches masked" (compressFrame normPayload) (compressFrame shiftedPayload)

  -- Dictionary compression & decompression (including overlap across dict/output boundary and >64KiB dict!).
  let dict = asciiBytes "COMMON_HEADER_PREFIX_0123456789_REPEATED_DICTIONARY_PAYLOAD_"
  let blockBody = asciiBytes "COMMON_HEADER_PREFIX_0123456789_REPEATED_DICTIONARY_PAYLOAD_TAIL!"
  let compDict = compressBlockWithDict dict blockBody
  let compNoDict = compressBlock blockBody
  check r "dict block smaller than no-dict block" (Array.length compDict < Array.length compNoDict)
  checkEq r "dict block decompress" (Right blockBody) (decompressBlockWithDict dict 1024 compDict)
  let compDictHC = compressBlockHCWithDict 9 dict blockBody
  checkEq r "dict block HC decompress" (Right blockBody) (decompressBlockWithDict dict 1024 compDictHC)
  let bigDict70k = genPrng 5555 70000 <> dict
  let compBigDict = compressBlockWithDict bigDict70k blockBody
  checkEq r "dict 70KiB fast roundtrip" (Right blockBody) (decompressBlockWithDict bigDict70k 1024 compBigDict)
  let compBigDictHC = compressBlockHCWithDict 6 bigDict70k blockBody
  checkEq r "dict 70KiB HC roundtrip" (Right blockBody) (decompressBlockWithDict bigDict70k 1024 compBigDictHC)
  checkEq r "dict empty src fast" [] (compressBlockWithDict dict [])
  checkEq r "dict empty src HC" [] (compressBlockHCWithDict 9 dict [])

  -- Hand-crafted overlapping match crossing dict -> output boundary:
  -- dict = [65, 66], block: token=0x13 (1 lit, 7 match), lit=67, offset=3 (starts at dict[0]=65),
  -- then token=0x50 + 5 trailing literals [1,2,3,4,5].
  -- Expected: [67, 65, 66, 67, 65, 66, 67, 65, 1, 2, 3, 4, 5].
  let crossDictBlock = [ 0x13, 67, 3, 0, 0x50, 1, 2, 3, 4, 5 ]
  checkEq r "dict-crossing overlap match"
    (Right [ 67, 65, 66, 67, 65, 66, 67, 65, 1, 2, 3, 4, 5 ])
    (decompressBlockWithDict [ 65, 66 ] 64 crossDictBlock)

  -- LZ4 Block spec conformance: literal-only blocks (0..5 bytes, including non-zero final match nibble)
  -- vs match followed by 0..5 trailing literals (LASTLITERALS = 5 rule, matching lz4 v1.11.1).
  checkEq r "block lit0 [0x00]" (Right []) (decompressBlock 64 [ 0x00 ])
  checkEq r "block lit0 non-zero match nibble [0x0F]" (Right []) (decompressBlock 64 [ 0x0F ])
  checkEq r "block lit1 [0x10, 65]" (Right [ 65 ]) (decompressBlock 64 [ 0x10, 65 ])
  checkEq r "block lit4 [0x40,1..4]" (Right [ 1, 2, 3, 4 ]) (decompressBlock 64 [ 0x40, 1, 2, 3, 4 ])
  checkEq r "block lit5 [0x50,1..5]" (Right [ 1, 2, 3, 4, 5 ]) (decompressBlock 64 [ 0x50, 1, 2, 3, 4, 5 ])
  checkEq r "block lit5 non-zero match nibble [0x53,1..5]" (Right [ 1, 2, 3, 4, 5 ]) (decompressBlock 64 [ 0x53, 1, 2, 3, 4, 5 ])
  checkEq r "block match+5 trailing literals valid"
    (Right [ 65, 65, 65, 65, 65, 1, 2, 3, 4, 5 ])
    (decompressBlock 64 [ 0x10, 65, 1, 0, 0x50, 1, 2, 3, 4, 5 ])
  checkEq r "block two-match+5 trailing literals valid"
    (Right [ 65, 65, 65, 65, 65, 66, 66, 66, 66, 66, 1, 2, 3, 4, 5 ])
    (decompressBlock 64 [ 0x10, 65, 1, 0, 0x10, 66, 1, 0, 0x50, 1, 2, 3, 4, 5 ])
  checkEq r "block zero-literal middle sequence valid"
    (Right [ 65, 65, 65, 65, 65, 65, 65, 65, 65, 1, 2, 3, 4, 5 ])
    (decompressBlock 64 [ 0x10, 65, 1, 0, 0x00, 1, 0, 0x50, 1, 2, 3, 4, 5 ])

  let shortTrailErr = Left (CorruptBlock "fewer than 5 trailing literals after match")
  checkEq r "reject match + 0 trailing literals" shortTrailErr (decompressBlock 64 [ 0x10, 65, 1, 0, 0x00 ])
  checkEq r "reject match + 1 trailing literal" shortTrailErr (decompressBlock 64 [ 0x10, 65, 1, 0, 0x10, 1 ])
  checkEq r "reject match + 2 trailing literals" shortTrailErr (decompressBlock 64 [ 0x10, 65, 1, 0, 0x20, 1, 2 ])
  checkEq r "reject match + 3 trailing literals" shortTrailErr (decompressBlock 64 [ 0x10, 65, 1, 0, 0x30, 1, 2, 3 ])
  checkEq r "reject match + 4 trailing literals" shortTrailErr (decompressBlock 64 [ 0x10, 65, 1, 0, 0x40, 1, 2, 3, 4 ])
  checkEq r "reject two-match + 4 trailing literals" shortTrailErr (decompressBlock 64 [ 0x10, 65, 1, 0, 0x10, 66, 1, 0, 0x40, 1, 2, 3, 4 ])

  -- Negative and zero maxOutputSize guards.
  checkEq r "reject decompressBlock maxOut=-1 empty" (Left (OutputLimitExceeded 0 (-1))) (decompressBlock (-1) [])
  checkEq r "reject decompressBlock maxOut=-1 [0x00]" (Left (OutputLimitExceeded 0 (-1))) (decompressBlock (-1) [ 0x00 ])
  checkEq r "reject decompressBlockWithDict maxOut=-1" (Left (OutputLimitExceeded 0 (-1))) (decompressBlockWithDict [ 65 ] (-1) [])
  checkEq r "allow decompressBlock maxOut=0 empty" (Right []) (decompressBlock 0 [])
  checkEq r "allow decompressBlock maxOut=0 [0x00]" (Right []) (decompressBlock 0 [ 0x00 ])
  checkEq r "reject decompressBlock maxOut=0 non-empty" (Left (OutputLimitExceeded 1 0)) (decompressBlock 0 [ 0x10, 65 ])

  -- Corrupt / malicious block inputs MUST fail with exact LZ4Error constructors.
  checkEq r "reject truncated lit ext 1" (Left (UnexpectedEOF "literal length extension")) (decompressBlock 64 [ 0xF0 ])
  checkEq r "reject truncated lit ext 2" (Left (UnexpectedEOF "literal length extension")) (decompressBlock 1024 [ 0xF0, 0xFF ])
  checkEq r "reject truncated literals" (Left (UnexpectedEOF "literal payload")) (decompressBlock 64 [ 0x50, 1, 2 ])
  checkEq r "reject truncated offset" (Left (UnexpectedEOF "match offset")) (decompressBlock 64 [ 0x10, 65, 1 ])
  checkEq r "reject zero offset" (Left (InvalidOffset 0 1)) (decompressBlock 64 [ 0x10, 65, 0, 0, 0x50, 1, 2, 3, 4, 5 ])
  checkEq r "reject oob offset" (Left (InvalidOffset 2 1)) (decompressBlock 64 [ 0x10, 65, 2, 0, 0x50, 1, 2, 3, 4, 5 ])
  checkEq r "reject truncated match ext 1" (Left (UnexpectedEOF "match length extension")) (decompressBlock 64 [ 0x1F, 65, 1, 0 ])
  checkEq r "reject truncated match ext 2" (Left (UnexpectedEOF "match length extension")) (decompressBlock 1024 [ 0x1F, 65, 1, 0, 0xFF ])
  checkEq r "reject end-on-match" (Left (CorruptBlock "block ended after match without trailing literals")) (decompressBlock 64 [ 0x10, 65, 1, 0 ])
  checkEq r "reject output limit exceeded" (Left (OutputLimitExceeded 5 4)) (decompressBlock 4 [ 0x50, 1, 2, 3, 4, 5 ])
  checkEq r "reject match bomb limit" (Left (OutputLimitExceeded 275 10)) (decompressBlock 10 [ 0x1F, 65, 1, 0, 0xFF, 0x00, 0x50, 1, 2, 3, 4, 5 ])

-- | 3. LZ4 Frame format tests (headers, all flag combos, dependent multi-block, incompressible, skippable, concat, corrupt).
runFrameTests :: Runner -> Effect Unit
runFrameTests r = do
  -- Empty input frame structure check.
  let emptyFrame = compressFrame []
  checkEq r "empty frame decompress" (Right []) (decompressFrame emptyFrame)
  -- Expected: Magic (04 22 4D 18) + FLG(0x64) + BD(0x70) + HC + EndMark(00 00 00 00) + XXH32([])(05 5d cc 02).
  checkEq r "empty frame length=15" 15 (Array.length emptyFrame)
  case inspectFrameHeader emptyFrame of
    Left err -> check r ("empty frame header parse failed: " <> show err) false
    Right info -> do
      checkEq r "empty frame blockMaxSize" Block4MB info.blockMaxSize
      checkEq r "empty frame blockIndependence" true info.blockIndependence
      checkEq r "empty frame blockChecksum" false info.blockChecksum
      checkEq r "empty frame contentChecksum" true info.contentChecksum
      checkEq r "empty frame contentSize" Nothing info.contentSize

  -- Test all combinations of block size, independence, blockChecksum, contentChecksum, contentSize, HC.
  let sample = genFuzzCase 7777 2 4096
  let
    optionMatrix =
      [ { name: "default-4m-indep", opts: defaultFrameOptions }
      , { name: "64k-indep-all-checks", opts: defaultFrameOptions { blockMaxSize = Block64KB, blockChecksum = true, contentChecksum = true, contentSize = true } }
      , { name: "64k-dep-all-checks", opts: defaultFrameOptions { blockMaxSize = Block64KB, blockIndependence = false, blockChecksum = true, contentChecksum = true, contentSize = true } }
      , { name: "256k-dep-nocrc", opts: defaultFrameOptions { blockMaxSize = Block256KB, blockIndependence = false, contentChecksum = false } }
      , { name: "1m-indep-size-hc6", opts: defaultFrameOptions { blockMaxSize = Block1MB, contentSize = true, compressionLevel = 6 } }
      , { name: "4m-dep-bx-hc9", opts: defaultFrameOptions { blockMaxSize = Block4MB, blockIndependence = false, blockChecksum = true, compressionLevel = 9 } }
      ]
    runOptMatrix idx = case Array.index optionMatrix idx of
      Nothing -> pure unit
      Just entry -> do
        let fr = compressFrameWith entry.opts sample
        checkEq r ("frame " <> entry.name) (Right sample) (decompressFrame fr)
        mixDigest r (xxh32 0 fr)
        runOptMatrix (idx + 1)
  runOptMatrix 0

  -- Multi-block dependent vs independent across 64 KiB block boundaries.
  -- Repeat a 65535-byte random block so every byte in block 2 is at exact max LZ4 offset 65535!
  let blockPattern = genPrng 9191 65535
  let multiDepInput = blockPattern <> blockPattern <> Array.slice 0 40000 blockPattern
  let frIndep = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockIndependence = true, blockChecksum = true, contentSize = true }) multiDepInput
  let frDep = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockIndependence = false, blockChecksum = true, contentSize = true }) multiDepInput
  let frDepHC = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockIndependence = false, blockChecksum = true, contentSize = true, compressionLevel = 9 }) multiDepInput
  checkEq r "multiblock indep roundtrip" (Right multiDepInput) (decompressFrame frIndep)
  checkEq r "multiblock dep roundtrip" (Right multiDepInput) (decompressFrame frDep)
  checkEq r "multiblock dep HC9 roundtrip" (Right multiDepInput) (decompressFrame frDepHC)
  check r "multiblock dep fast saves >50KB vs indep" (Array.length frDep + 50000 < Array.length frIndep)
  check r "multiblock dep HC9 compresses >2x smaller than indep" (Array.length frDepHC * 2 < Array.length frIndep)
  -- Also test exact 65536-byte distance (1 byte past max 16-bit offset) roundtrips cleanly.
  let block65536 = genPrng 9192 65536
  let multi65536 = block65536 <> block65536
  let frDep65536 = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockIndependence = false, blockChecksum = true }) multi65536
  checkEq r "multiblock dep 65536-dist roundtrip" (Right multi65536) (decompressFrame frDep65536)

  -- Incompressible random data triggers uncompressed block flag (bit 31 = 1).
  let randBlock = genPrng 314159 2000
  let frRand = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockChecksum = true }) randBlock
  -- Header is 7 bytes, block header is at offset 7..10; high byte (offset 10) must have bit 7 (0x80) set!
  check r "incompressible block sets uncompressed flag" ((unsafeByteAt frRand 10 .&. 0x80) /= 0)
  checkEq r "incompressible frame roundtrip" (Right randBlock) (decompressFrame frRand)

  -- Concatenated frames + Skippable frames (0x184D2A50 and 0x184D2A5F).
  let partA = asciiBytes "First LZ4 Frame Payload!"
  let partB = asciiBytes "Second LZ4 Frame Payload After Skippable Frame!"
  let
    skippable1 = ST.run do
      a <- STArray.new
      pushU32LE 0x184D2A50 a
      pushU32LE 5 a
      _ <- STArray.pushAll [ 0xDE, 0xAD, 0xBE, 0xEF, 0x42 ] a
      STArray.unsafeFreeze a
    skippable2 = ST.run do
      a <- STArray.new
      pushU32LE 0x184D2A5F a
      pushU32LE 0 a
      STArray.unsafeFreeze a
  let concatStream = skippable2 <> compressFrame partA <> skippable1 <> compressFrame partB
  checkEq r "concatenated + skippable frames" (Right (partA <> partB)) (decompressFrame concatStream)

  -- Corrupt frame rejection tests with VALID recomputed Header Checksums and EXACT LZ4Error assertions.
  let
    recomputeHC arr =
      let
        flg = unsafeByteAt arr 4 .&. 0xFF
        cLen = if (flg .&. 0x08) /= 0 then 8 else 0
        dLen = if (flg .&. 0x01) /= 0 then 4 else 0
        hcPos = 6 + cLen + dLen
        hc = (xxh32Slice 0 arr 4 (hcPos - 4) `zshr` 8) .&. 0xFF
      in
        case Array.updateAt hcPos hc arr of
          Just a -> a
          Nothing -> arr

    flipByte idx arr = case Array.modifyAt idx (\b -> b `xor` 0x01) arr of
      Just a -> a
      Nothing -> arr

    setByte idx val arr = case Array.updateAt idx val arr of
      Just a -> a
      Nothing -> arr

    mkFrameHdr flg bd mCSize mDictId = ST.run do
      a <- STArray.new
      pushU32LE lz4FrameMagic a
      desc <- STArray.new
      _ <- STArray.push flg desc
      _ <- STArray.push bd desc
      case mCSize of
        Nothing -> pure unit
        Just { lo, hi } -> do
          pushU32LE lo desc
          pushU32LE hi desc
      case mDictId of
        Nothing -> pure unit
        Just did -> pushU32LE did desc
      df <- STArray.unsafeFreeze desc
      let hc = (xxh32 0 df `zshr` 8) .&. 0xFF
      ST.for 0 (Array.length df) \i -> do
        _ <- STArray.push (unsafeByteAt df i) a
        pure unit
      _ <- STArray.push hc a
      STArray.unsafeFreeze a

    mkU32 v = ST.run do
      a <- STArray.new
      pushU32LE v a
      STArray.unsafeFreeze a

  checkEq r "reject empty frame" (Left (UnexpectedEOF "empty frame input")) (decompressFrame [])
  checkEq r "reject truncated magic" (Left (UnexpectedEOF "frame magic")) (decompressFrame [ 0x04, 0x22, 0x4D ])
  checkEq r "reject bad magic" (Left (InvalidMagic 0)) (decompressFrame [ 0x00, 0x00, 0x00, 0x00, 0x64, 0x70, 0x00 ])
  checkEq r "reject legacy magic" (Left (InvalidMagic 0x184C2102)) (decompressFrame (mkU32 0x184C2102 <> [ 0, 0, 0, 0 ]))

  -- Negative and zero output limits on frames.
  checkEq r "reject frame maxOut=-1 emptyFrame" (Left (OutputLimitExceeded 0 (-1))) (decompressFrameWithLimit (-1) emptyFrame)
  checkEq r "allow frame maxOut=0 emptyFrame" (Right []) (decompressFrameWithLimit 0 emptyFrame)
  checkEq r "reject frame maxOut=0 non-empty" (Left (OutputLimitExceeded 1 0)) (decompressFrameWithLimit 0 (compressFrame [ 65 ]))

  -- Uncompressed 0-byte block (0x80000000) & standalone skippable frame & invalid skippable sizes.
  let uncompZeroBlkFrame = mkFrameHdr 0x60 0x40 Nothing Nothing <> mkU32 (-2147483648) <> mkU32 0
  checkEq r "allow uncompressed 0-byte block" (Right []) (decompressFrame uncompZeroBlkFrame)
  checkEq r "allow standalone skippable frame" (Right []) (decompressFrame skippable1)
  checkEq r "reject skippable size 0x80000000"
    (Left (UnexpectedEOF "skippable frame payload"))
    (decompressFrame (mkU32 0x184D2A50 <> mkU32 (-2147483648) <> [ 1, 2, 3 ]))
  checkEq r "reject skippable size 0xFFFFFFFF"
    (Left (UnexpectedEOF "skippable frame payload"))
    (decompressFrame (mkU32 0x184D2A50 <> mkU32 (-1) <> [ 1, 2, 3 ]))
  checkEq r "reject trailing 1B garbage" (Left (UnexpectedEOF "frame magic")) (decompressFrame (emptyFrame <> [ 0xFF ]))
  checkEq r "reject trailing 4B garbage" (Left (InvalidMagic 0x44332211)) (decompressFrame (emptyFrame <> [ 0x11, 0x22, 0x33, 0x44 ]))

  let validPayload = asciiBytes "Hello corrupt frame test payload 1234567890!"
  let validFr = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockChecksum = true, contentSize = true }) validPayload

  -- Header flag / version / BD checks WITH RECOMPUTED VALID HC (kills M04, M05, M06, M13!).
  let flgVal = unsafeByteAt validFr 4 .&. 0xFF
  let bdVal = unsafeByteAt validFr 5 .&. 0xFF
  checkEq r "reject FLG reserved bit (valid HC)"
    (Left (ReservedBitsSet "FLG" (flgVal .|. 0x02)))
    (decompressFrame (recomputeHC (setByte 4 (flgVal .|. 0x02) validFr)))
  checkEq r "reject FLG version=0 (valid HC)"
    (Left (UnsupportedVersion 0))
    (decompressFrame (recomputeHC (setByte 4 (flgVal .&. 0x3F) validFr)))
  checkEq r "reject FLG version=2 (valid HC)"
    (Left (UnsupportedVersion 2))
    (decompressFrame (recomputeHC (setByte 4 ((flgVal .&. 0x3F) .|. 0x80) validFr)))
  checkEq r "reject FLG version=3 (valid HC)"
    (Left (UnsupportedVersion 3))
    (decompressFrame (recomputeHC (setByte 4 ((flgVal .&. 0x3F) .|. 0xC0) validFr)))
  checkEq r "reject BD high reserved bit (valid HC)"
    (Left (ReservedBitsSet "BD" (bdVal .|. 0x80)))
    (decompressFrame (recomputeHC (setByte 5 (bdVal .|. 0x80) validFr)))
  checkEq r "reject BD low reserved bit (valid HC)"
    (Left (ReservedBitsSet "BD" (bdVal .|. 0x01)))
    (decompressFrame (recomputeHC (setByte 5 (bdVal .|. 0x01) validFr)))
  checkEq r "reject BD blockMaxSize code=0 (valid HC)" (Left (InvalidBlockMaxSize 0)) (decompressFrame (recomputeHC (setByte 5 0x00 validFr)))
  checkEq r "reject BD blockMaxSize code=1 (valid HC)" (Left (InvalidBlockMaxSize 1)) (decompressFrame (recomputeHC (setByte 5 0x10 validFr)))
  checkEq r "reject BD blockMaxSize code=2 (valid HC)" (Left (InvalidBlockMaxSize 2)) (decompressFrame (recomputeHC (setByte 5 0x20 validFr)))
  checkEq r "reject BD blockMaxSize code=3 (valid HC)" (Left (InvalidBlockMaxSize 3)) (decompressFrame (recomputeHC (setByte 5 0x30 validFr)))

  -- Header Checksum vs ContentSize ordering & 2GiB/4GiB ContentSize errors.
  let expectedHCVal = unsafeByteAt validFr 14 .&. 0xFF
  checkEq r "reject bad header checksum"
    (Left (HeaderChecksumMismatch expectedHCVal (expectedHCVal `xor` 0x01)))
    (decompressFrame (flipByte 14 validFr))
  -- Corrupt upper ContentSize byte WITHOUT recomputing HC must report HeaderChecksumMismatch, not UnsupportedContentSize.
  let corruptHiCSizeNoHC = flipByte 10 validFr
  case decompressFrame corruptHiCSizeNoHC of
    Left (HeaderChecksumMismatch _ _) -> check r "corrupt upper ContentSize reports HeaderChecksumMismatch" true
    other -> check r ("corrupt upper ContentSize expected HeaderChecksumMismatch, got " <> show other) false
  -- Valid HC with 2 GiB (0x80000000, hi=0) and 4 GiB (0, hi=1) ContentSize.
  let fr2GiB = mkFrameHdr 0x68 0x40 (Just { lo: -2147483648, hi: 0 }) Nothing <> mkU32 0
  checkEq r "reject 2GiB contentSize unambiguously" (Left (UnsupportedContentSize (-2147483648) 0)) (decompressFrame fr2GiB)
  let fr4GiB = mkFrameHdr 0x68 0x40 (Just { lo: 0, hi: 1 }) Nothing <> mkU32 0
  checkEq r "reject 4GiB contentSize unambiguously" (Left (UnsupportedContentSize 0 1)) (decompressFrame fr4GiB)

  -- ContentSizeMismatch WITH RECOMPUTED VALID HC (kills M02!).
  let actualLen = Array.length validPayload
  let badCSizeFr = recomputeHC (setByte 6 ((actualLen + 1) .&. 0xFF) validFr)
  checkEq r "reject ContentSizeMismatch (valid HC)"
    (Left (ContentSizeMismatch (actualLen + 1) actualLen))
    (decompressFrame badCSizeFr)
  let emptyCSize0 = compressFrameWith (defaultFrameOptions { contentSize = true, contentChecksum = false }) []
  checkEq r "empty frame contentSize=0 valid" (Right []) (decompressFrame emptyCSize0)
  let emptyCSize1 = recomputeHC (setByte 6 1 emptyCSize0)
  checkEq r "empty frame contentSize=1 mismatch" (Left (ContentSizeMismatch 1 0)) (decompressFrame emptyCSize1)

  -- ContentChecksumMismatch & truncated content checksum.
  let goodCCRC = readU32LE validFr (Array.length validFr - 4)
  let badCCRCFr = flipByte (Array.length validFr - 1) validFr
  checkEq r "reject bad content checksum"
    (Left (ContentChecksumMismatch (goodCCRC `xor` (1 `shl` 24)) goodCCRC))
    (decompressFrame badCCRCFr)
  checkEq r "reject truncated content checksum"
    (Left (UnexpectedEOF "content checksum"))
    (decompressFrame (Array.slice 0 (Array.length validFr - 1) validFr))

  -- BlockChecksumMismatch on BOTH compressed and uncompressed blocks with contentChecksum=false (kills M01!).
  -- Flipping the block checksum bytes directly leaves the block payload valid so ONLY block checksum verification catches it.
  let compNoCCRC = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockChecksum = true, contentChecksum = false }) (genRepeat (asciiBytes "BLOCK_CRC_COMP_TEST_") 500)
  -- Frame layout (contentChecksum=false): [7B hdr][4B blkHdr][compLen B payload][4B blkCRC][4B endMark=0]
  let blkCrcPosComp = Array.length compNoCCRC - 8
  let goodBlkCRCComp = readU32LE compNoCCRC blkCrcPosComp
  checkEq r "reject bad block checksum (compressed, no content CRC)"
    (Left (BlockChecksumMismatch (goodBlkCRCComp `xor` 1) goodBlkCRCComp))
    (decompressFrame (flipByte blkCrcPosComp compNoCCRC))

  let uncompNoCCRC = compressFrameWith (defaultFrameOptions { blockMaxSize = Block64KB, blockChecksum = true, contentChecksum = false }) (genPrng 8080 300)
  let blkCrcPosUncomp = Array.length uncompNoCCRC - 8
  let goodBlkCRCUncomp = readU32LE uncompNoCCRC blkCrcPosUncomp
  checkEq r "reject bad block checksum (uncompressed, no content CRC)"
    (Left (BlockChecksumMismatch (goodBlkCRCUncomp `xor` 1) goodBlkCRCUncomp))
    (decompressFrame (flipByte blkCrcPosUncomp uncompNoCCRC))

  -- BlockTooLarge for compressed and uncompressed blocks + decompressed block > maxBlkBytes (kills M03!).
  let hdr64k = mkFrameHdr 0x60 0x40 Nothing Nothing
  checkEq r "reject BlockTooLarge (compressed blkSize=65537 in 64K)"
    (Left (BlockTooLarge 65537 65536))
    (decompressFrame (hdr64k <> mkU32 65537))
  checkEq r "reject BlockTooLarge (uncompressed blkSize=65537 in 64K)"
    (Left (BlockTooLarge 65537 65536))
    (decompressFrame (hdr64k <> mkU32 (65537 .|. (-2147483648))))
  -- Tiny RLE block decompressing to 65537 bytes (1 lit + match 65531 + 5 lits = 65537) inside 64K frame.
  let
    rle65537Blk = ST.run do
      a <- STArray.new
      -- token=0x1F (1 lit, 19+ match), lit=65, offset=1 (LE: 1, 0)
      -- need matchLen = 65531 -> ext = 65531 - 19 = 65512 = 256*255 + 232
      _ <- STArray.push 0x1F a
      _ <- STArray.push 65 a
      _ <- STArray.push 1 a
      _ <- STArray.push 0 a
      ST.for 0 256 \_ -> do
        _ <- STArray.push 255 a
        pure unit
      _ <- STArray.push 232 a
      _ <- STArray.push 0x50 a
      ST.for 0 5 \i -> do
        _ <- STArray.push (1 + i) a
        pure unit
      STArray.unsafeFreeze a
  let frRle65537 = hdr64k <> mkU32 (Array.length rle65537Blk) <> rle65537Blk <> mkU32 0
  case decompressFrame frRle65537 of
    Left (OutputLimitExceeded _ 65536) -> check r "reject 65537B decompressed block in 64K frame" true
    other -> check r ("reject 65537B decompressed block expected OutputLimitExceeded _ 65536, got " <> show other) false

  -- Block independence (-BI) isolation vs dependent (-BD) cross-block reference (kills M07!).
  -- Block 1: 10 literals [65..74]; Block 2: match at offset 10 (into Block 1!) + 5 literals [1..5].
  let blk1Comp = [ 0xA0, 65, 66, 67, 68, 69, 70, 71, 72, 73, 74 ]
  let blk1Raw = [ 65, 66, 67, 68, 69, 70, 71, 72, 73, 74 ]
  let blk2RefBlk1 = [ 0x00, 10, 0, 0x50, 1, 2, 3, 4, 5 ]
  let expectedTwoBlk = [ 65, 66, 67, 68, 69, 70, 71, 72, 73, 74, 65, 66, 67, 68, 1, 2, 3, 4, 5 ]
  let frDepTwoBlk = mkFrameHdr 0x40 0x40 Nothing Nothing <> mkU32 (Array.length blk1Comp) <> blk1Comp <> mkU32 (Array.length blk2RefBlk1) <> blk2RefBlk1 <> mkU32 0
  let frIndepTwoBlk = mkFrameHdr 0x60 0x40 Nothing Nothing <> mkU32 (Array.length blk1Comp) <> blk1Comp <> mkU32 (Array.length blk2RefBlk1) <> blk2RefBlk1 <> mkU32 0
  let frDepUncompBlk1 = mkFrameHdr 0x40 0x40 Nothing Nothing <> mkU32 (10 .|. (-2147483648)) <> blk1Raw <> mkU32 (Array.length blk2RefBlk1) <> blk2RefBlk1 <> mkU32 0
  checkEq r "dependent (-BD) block 2 references block 1" (Right expectedTwoBlk) (decompressFrame frDepTwoBlk)
  checkEq r "independent (-BI) block 2 rejects block 1 ref" (Left (InvalidOffset 10 0)) (decompressFrame frIndepTwoBlk)
  checkEq r "dependent (-BD) block 2 references uncompressed block 1" (Right expectedTwoBlk) (decompressFrame frDepUncompBlk1)
  -- Concatenated -BD frames must NOT share history across frame boundaries.
  let fr1Only = mkFrameHdr 0x40 0x40 Nothing Nothing <> mkU32 (Array.length blk1Comp) <> blk1Comp <> mkU32 0
  let fr2RefPrevFrame = mkFrameHdr 0x40 0x40 Nothing Nothing <> mkU32 (Array.length blk2RefBlk1) <> blk2RefBlk1 <> mkU32 0
  checkEq r "concatenated -BD frames isolate history" (Left (InvalidOffset 10 0)) (decompressFrame (fr1Only <> fr2RefPrevFrame))

  -- Multi-block frame with small unaligned blocks [5, 7, 11, 20, 1] + contentChecksum=true (kills M08!).
  let u1 = asciiBytes "HELLO"
  let u2 = asciiBytes "WORLD!!"
  let u3 = asciiBytes "UNALIGNED11"
  let u4 = asciiBytes "TWENTY_BYTES_PAYLOAD"
  let u5 = [ 0x2A ]
  let unalignedFull = u1 <> u2 <> u3 <> u4 <> u5
  let u4Comp = compressBlock u4
  let
    unalignedFrame =
      mkFrameHdr 0x64 0x40 Nothing Nothing
        <> mkU32 (5 .|. (-2147483648)) <> u1
        <> mkU32 (7 .|. (-2147483648)) <> u2
        <> mkU32 (11 .|. (-2147483648)) <> u3
        <> mkU32 (Array.length u4Comp) <> u4Comp
        <> mkU32 (1 .|. (-2147483648)) <> u5
        <> mkU32 0
        <> mkU32 (xxh32 0 unalignedFull)
  checkEq r "multi-block unaligned [5,7,11,20,1] content CRC" (Right unalignedFull) (decompressFrame unalignedFrame)
  case decompressFrame (flipByte (Array.length unalignedFrame - 1) unalignedFrame) of
    Left (ContentChecksumMismatch _ _) -> check r "multi-block unaligned bad CRC rejected" true
    other -> check r ("multi-block unaligned bad CRC expected ContentChecksumMismatch, got " <> show other) false

  -- FLG.DictID = 1 headers + decompressFrameWithDict (-BI, -BD, uncompressed block 1, concat).
  let frameDict = asciiBytes "FRAME_DICT_0123456789_SHARED_"
  let dictIdVal = 0x12345678
  let dictHdrNoCS = mkFrameHdr 0x61 0x40 Nothing (Just dictIdVal)
  let dictHdrWithCS = mkFrameHdr 0x69 0x40 (Just { lo: 5, hi: 0 }) (Just dictIdVal)
  case inspectFrameHeader (dictHdrNoCS <> mkU32 0) of
    Right info -> do
      checkEq r "inspectFrameHeader dictId" (Just dictIdVal) info.dictId
      checkEq r "inspectFrameHeader dict headerLength=11" 11 info.headerLength
    Left err -> check r ("inspectFrameHeader dictId failed: " <> show err) false
  case inspectFrameHeader (dictHdrWithCS <> mkU32 0) of
    Right info -> do
      checkEq r "inspectFrameHeader dict+csize dictId" (Just dictIdVal) info.dictId
      checkEq r "inspectFrameHeader dict+csize headerLength=19" 19 info.headerLength
    Left err -> check r ("inspectFrameHeader dict+csize failed: " <> show err) false
  -- Frame with DictID header whose blocks do NOT reference the dict succeeds without supplying dict.
  let noDictRefBlk = [ 0x50, 65, 66, 67, 68, 69 ]
  checkEq r "DictID frame without dict ref succeeds"
    (Right [ 65, 66, 67, 68, 69 ])
    (decompressFrame (dictHdrWithCS <> mkU32 (Array.length noDictRefBlk) <> noDictRefBlk <> mkU32 0))
  -- Frame whose blocks DO reference the dict: fails without dict, succeeds with decompressFrameWithDict!
  let dictBody1 = asciiBytes "FRAME_DICT_0123456789_SHARED_BLK1!"
  let dictBody2 = asciiBytes "FRAME_DICT_0123456789_SHARED_BLK2!"
  let dictBlk1 = compressBlockWithDict frameDict dictBody1
  let dictBlk2 = compressBlockWithDict frameDict dictBody2
  let
    frDictBI =
      mkFrameHdr 0x65 0x40 Nothing (Just dictIdVal)
        <> mkU32 (Array.length dictBlk1) <> dictBlk1
        <> mkU32 (Array.length dictBlk2) <> dictBlk2
        <> mkU32 0
        <> mkU32 (xxh32 0 (dictBody1 <> dictBody2))
  case decompressFrame frDictBI of
    Left (InvalidOffset _ 0) -> check r "DictID -BI frame rejected without dict" true
    other -> check r ("DictID -BI without dict expected InvalidOffset _ 0, got " <> show other) false
  checkEq r "DictID -BI 2-block decompressFrameWithDict"
    (Right (dictBody1 <> dictBody2))
    (decompressFrameWithDict frameDict frDictBI)
  -- Dependent (-BD) frame with dict: uncompressed block 1 + compressed block 2 referencing dict AND block 1!
  let depUncompB1 = asciiBytes "UNCOMP_B1_"
  let depB2Payload = asciiBytes "UNCOMP_B1_FRAME_DICT_0123456789_SHARED_END!"
  let depB2Comp = compressBlockWithDict (frameDict <> depUncompB1) depB2Payload
  let
    frDictBD =
      mkFrameHdr 0x45 0x40 Nothing (Just dictIdVal)
        <> mkU32 (Array.length depUncompB1 .|. (-2147483648)) <> depUncompB1
        <> mkU32 (Array.length depB2Comp) <> depB2Comp
        <> mkU32 0
        <> mkU32 (xxh32 0 (depUncompB1 <> depB2Payload))
  checkEq r "DictID -BD uncomp+dep decompressFrameWithDict"
    (Right (depUncompB1 <> depB2Payload))
    (decompressFrameWithDict frameDict frDictBD)
  checkEq r "DictID concatenated frames decompressFrameWithDict"
    (Right (dictBody1 <> dictBody2 <> depUncompB1 <> depB2Payload))
    (decompressFrameWithDict frameDict (frDictBI <> frDictBD))

  -- Reject output limit exceeded on frame & truncated skippable frame.
  checkEq r "reject frame output limit exceeded" (Left (OutputLimitExceeded 44 10)) (decompressFrameWithLimit 10 validFr)
  checkEq r "reject truncated skippable frame" (Left (UnexpectedEOF "skippable frame payload")) (decompressFrame [ 0x50, 0x2A, 0x4D, 0x18, 0x10, 0x00, 0x00, 0x00, 0x01 ])

-- | 4. Seeded deterministic fuzzing (40 varied cases across block + frame fast/HC/dep).
runFuzzTests :: Runner -> Effect Unit
runFuzzTests r = do
  let
    step i
      | i >= 40 = pure unit
      | otherwise = do
          let mode = i `mod` 5
          let len = (i * 197 + 13) `mod` 4096
          let payload = genFuzzCase (0x13579BDF + i * 7919) mode len
          let
            opts =
              defaultFrameOptions
                { blockMaxSize = if (i .&. 1) == 0 then Block64KB else Block256KB
                , blockIndependence = (i .&. 2) == 0
                , blockChecksum = (i .&. 4) /= 0
                , contentChecksum = (i .&. 8) == 0
                , contentSize = (i .&. 16) /= 0
                , compressionLevel = if (i `mod` 7) == 0 then 6 else 1
                }
          let fr = compressFrameWith opts payload
          case decompressFrame fr of
            Left err -> check r ("fuzz#" <> show i <> " err=" <> show err) false
            Right dec -> do
              checkEq r ("fuzz#" <> show i <> " len=" <> show len) payload dec
              mixDigest r (xxh32 i fr)
          step (i + 1)
  step 0

main :: Effect Unit
main = do
  r <- newRunner
  runXXHashTests r
  runBlockTests r
  runFrameTests r
  runFuzzTests r
  p <- Ref.read r.passed
  f <- Ref.read r.failed
  d <- Ref.read r.digest
  log ("TESTS passed=" <> show p <> " failed=" <> show f <> " digest=" <> u32ToHex d)
  when (f > 0) do
    throw ("TEST SUITE FAILED: " <> show f <> " failures")
