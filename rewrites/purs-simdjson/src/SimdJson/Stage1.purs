module SimdJson.Stage1
  ( StructuralIndex(..)
  , scanStructural
  , scanStructuralWith
  , swarHasSpecialStringByte
  , swarHasZeroByte
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Either (Either(..))
import Data.Int.Bits (shl, xor, (.&.), (.|.))
import Partial.Unsafe (unsafePartial)
import SimdJson.Types (ErrorKind(..), ParseConfig, ParseError(..), defaultParseConfig)
import SimdJson.Utf8 (unsafeByteAt, validateUtf8At)

-- | Result of Stage-1 SWAR/bitmask structural scanning.
-- | `offsets` contains byte indices of every structural character outside strings
-- | (`{`, `}`, `[`, `]`, `:`, `,`), in document order.
type StructuralIndex =
  { offsets :: Array Int
  , stringCount :: Int
  , maxDepth :: Int
  , byteLen :: Int
  }

-- | 0x80808080 represented as signed 32-bit Int (-2139062144).
mask80 :: Int
mask80 = -2139062144

-- | 0x01010101
mask01 :: Int
mask01 = 16843009

-- | 0x20202020 (4 ASCII spaces)
wordSpaces :: Int
wordSpaces = 538976288

-- | 0x22222222 (4 ASCII double quotes)
wordQuotes :: Int
wordQuotes = 572662306

-- | 0x5C5C5C5C (4 ASCII backslashes)
wordBslashes :: Int
wordBslashes = 1549556828

-- | Classic Mycroft/SWAR zero-byte test across 4 packed byte lanes in a 32-bit word.
-- | Returns non-zero iff at least one byte lane of `v` equals 0x00.
swarHasZeroByte :: Int -> Int
swarHasZeroByte v = ((v - mask01) .&. (v `xor` (-1))) .&. mask80

-- | SWAR parallel 4-byte test inside a JSON string.
-- | Given 4 bytes packed little-endian into `w`:
-- | Returns 0 iff ALL 4 bytes are safe printable ASCII (0x20..0x7F, neither '"' nor '\\').
-- | Returns non-zero if any byte is < 0x20 (control), >= 0x80 (non-ASCII), '"' or '\\'.
swarHasSpecialStringByte :: Int -> Int
swarHasSpecialStringByte w =
  let
    hiBits = w .&. mask80
    ctrlBits = (w - wordSpaces) .&. mask80
    qMask = swarHasZeroByte (w `xor` wordQuotes)
    eMask = swarHasZeroByte (w `xor` wordBslashes)
  in
    (hiBits .|. ctrlBits) .|. (qMask .|. eMask)

-- | Stage-1 structural scanner with default config (maxDepth = 1024).
scanStructural :: Array Int -> Either ParseError StructuralIndex
scanStructural = scanStructuralWith defaultParseConfig

-- | Stage-1 SWAR + bitmask structural scanner.
-- | Scans the UTF-8 byte stream in a single linear pass using 4-byte SWAR fast paths
-- | for plain ASCII string interiors and space runs, while validating UTF-8, string
-- | control characters, escape characters, bracket matching, and nesting depth.
scanStructuralWith :: ParseConfig -> Array Int -> Either ParseError StructuralIndex
scanStructuralWith cfg bytes = ST.run do
  let len = Array.length bytes
  let limit4 = len - 3
  let maxDepth = cfg.maxDepth
  -- Skip optional UTF-8 BOM (EF BB BF), matching simdjson.
  let
    startPos =
      if len >= 3 then
        if unsafeByteAt bytes 0 == 0xEF then
          if unsafeByteAt bytes 1 == 0xBB then
            if unsafeByteAt bytes 2 == 0xBF then 3 else 0
          else 0
        else 0
      else 0

  offs <- STArray.new
  let stackCap = if maxDepth > 0 then maxDepth + 2 else 64
  openStack <- STArray.unsafeThaw (Array.replicate stackCap 0)
  posRef <- STRef.new startPos
  inStrRef <- STRef.new false
  strCountRef <- STRef.new 0
  depthRef <- STRef.new 0
  maxDepthRef <- STRef.new 0
  -- errCode: 0 = ok, >0 = error kind tag
  errCodeRef <- STRef.new 0
  errOffRef <- STRef.new 0
  errByteRef <- STRef.new 0

  ST.while
    ( do
        p <- STRef.read posRef
        ec <- STRef.read errCodeRef
        pure (p < len && ec == 0)
    )
    ( do
        p <- STRef.read posRef
        inStr <- STRef.read inStrRef
        if inStr then do
          -- SWAR 4-byte fast path inside string: skip 4 clean ASCII bytes per iteration.
          if p < limit4 then do
            let b0 = unsafeByteAt bytes p
            let b1 = unsafeByteAt bytes (p + 1)
            let b2 = unsafeByteAt bytes (p + 2)
            let b3 = unsafeByteAt bytes (p + 3)
            if ((b0 .|. b1 .|. b2 .|. b3) .&. (-256)) /= 0 then do
              _ <- STRef.write p errOffRef
              void (STRef.write 1 errCodeRef)
            else do
              let w = b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16) .|. (b3 `shl` 24)
              if swarHasSpecialStringByte w == 0 then
                void (STRef.write (p + 4) posRef)
              else
                -- Inspect byte p directly (single-byte step handles quote/escape/ctrl/UTF-8)
                if b0 == 0x22 then do
                  _ <- STRef.write false inStrRef
                  void (STRef.write (p + 1) posRef)
                else if b0 == 0x5C then
                  let p1 = p + 1
                  in if p1 >= len then do
                       _ <- STRef.write len errOffRef
                       void (STRef.write 2 errCodeRef)
                     else
                       let esc = unsafeByteAt bytes p1
                       in if esc == 0x22 || esc == 0x5C || esc == 0x2F || esc == 0x62
                            || esc == 0x66 || esc == 0x6E || esc == 0x72 || esc == 0x74 || esc == 0x75 then
                            void (STRef.write (p1 + 1) posRef)
                          else if esc >= 0 && esc < 0x20 then do
                            _ <- STRef.write p1 errOffRef
                            _ <- STRef.write esc errByteRef
                            void (STRef.write 3 errCodeRef)
                          else do
                            _ <- STRef.write p1 errOffRef
                            void (STRef.write 4 errCodeRef)
                else if b0 < 0x20 then do
                  _ <- STRef.write p errOffRef
                  _ <- STRef.write b0 errByteRef
                  void (STRef.write 3 errCodeRef)
                else if b0 < 0x80 then
                  void (STRef.write (p + 1) posRef)
                else
                  let nextPos = validateUtf8At bytes len p
                  in if nextPos >= 0 then
                       void (STRef.write nextPos posRef)
                     else do
                       _ <- STRef.write p errOffRef
                       void (STRef.write 1 errCodeRef)
          else do
            let b = unsafeByteAt bytes p
            if b < 0 || b > 0xFF then do
              _ <- STRef.write p errOffRef
              void (STRef.write 1 errCodeRef)
            else if b == 0x22 then do
              _ <- STRef.write false inStrRef
              void (STRef.write (p + 1) posRef)
            else if b == 0x5C then
              let p1 = p + 1
              in if p1 >= len then do
                   _ <- STRef.write len errOffRef
                   void (STRef.write 2 errCodeRef)
                 else
                   let esc = unsafeByteAt bytes p1
                   in if esc == 0x22 || esc == 0x5C || esc == 0x2F || esc == 0x62
                        || esc == 0x66 || esc == 0x6E || esc == 0x72 || esc == 0x74 || esc == 0x75 then
                        void (STRef.write (p1 + 1) posRef)
                      else if esc >= 0 && esc < 0x20 then do
                        _ <- STRef.write p1 errOffRef
                        _ <- STRef.write esc errByteRef
                        void (STRef.write 3 errCodeRef)
                      else do
                        _ <- STRef.write p1 errOffRef
                        void (STRef.write 4 errCodeRef)
            else if b < 0x20 then do
              _ <- STRef.write p errOffRef
              _ <- STRef.write b errByteRef
              void (STRef.write 3 errCodeRef)
            else if b < 0x80 then
              void (STRef.write (p + 1) posRef)
            else
              let nextPos = validateUtf8At bytes len p
              in if nextPos >= 0 then
                   void (STRef.write nextPos posRef)
                 else do
                   _ <- STRef.write p errOffRef
                   void (STRef.write 1 errCodeRef)
        else do
          -- Outside string: SWAR 4-space skip fast path.
          let b = unsafeByteAt bytes p
          if b == 0x20 then
            if p < limit4 then
              let
                b1 = unsafeByteAt bytes (p + 1)
                b2 = unsafeByteAt bytes (p + 2)
                b3 = unsafeByteAt bytes (p + 3)
              in if b1 == 0x20 && b2 == 0x20 && b3 == 0x20 then
                   void (STRef.write (p + 4) posRef)
                 else
                   void (STRef.write (p + 1) posRef)
            else
              void (STRef.write (p + 1) posRef)
          else if b == 0x22 then do
            _ <- STRef.write true inStrRef
            sc <- STRef.read strCountRef
            _ <- STRef.write (sc + 1) strCountRef
            void (STRef.write (p + 1) posRef)
          else if b == 0x7B then do
            dPrev <- STRef.read depthRef
            let d = dPrev + 1
            if d > maxDepth then do
              _ <- STRef.write p errOffRef
              void (STRef.write 5 errCodeRef)
            else do
              _ <- STArray.push p offs
              unsafePartial (STArrayP.poke dPrev 0x7D openStack)
              _ <- STRef.write d depthRef
              md <- STRef.read maxDepthRef
              if d > md then void (STRef.write d maxDepthRef) else pure unit
              void (STRef.write (p + 1) posRef)
          else if b == 0x5B then do
            dPrev <- STRef.read depthRef
            let d = dPrev + 1
            if d > maxDepth then do
              _ <- STRef.write p errOffRef
              void (STRef.write 5 errCodeRef)
            else do
              _ <- STArray.push p offs
              unsafePartial (STArrayP.poke dPrev 0x5D openStack)
              _ <- STRef.write d depthRef
              md <- STRef.read maxDepthRef
              if d > md then void (STRef.write d maxDepthRef) else pure unit
              void (STRef.write (p + 1) posRef)
          else if b == 0x7D || b == 0x5D then do
            dPrev <- STRef.read depthRef
            if dPrev <= 0 then do
              _ <- STRef.write p errOffRef
              _ <- STRef.write b errByteRef
              void (STRef.write 6 errCodeRef)
            else do
              expected <- unsafePartial (STArrayP.peek (dPrev - 1) openStack)
              if expected == b then do
                _ <- STArray.push p offs
                _ <- STRef.write (dPrev - 1) depthRef
                void (STRef.write (p + 1) posRef)
              else do
                _ <- STRef.write p errOffRef
                _ <- STRef.write b errByteRef
                void (STRef.write 6 errCodeRef)
          else if b == 0x3A then do
            dPrev <- STRef.read depthRef
            if dPrev <= 0 then do
              _ <- STRef.write p errOffRef
              _ <- STRef.write b errByteRef
              void (STRef.write 6 errCodeRef)
            else do
              expected <- unsafePartial (STArrayP.peek (dPrev - 1) openStack)
              if expected == 0x7D then do
                _ <- STArray.push p offs
                void (STRef.write (p + 1) posRef)
              else do
                _ <- STRef.write p errOffRef
                _ <- STRef.write b errByteRef
                void (STRef.write 6 errCodeRef)
          else if b == 0x2C then do
            dPrev <- STRef.read depthRef
            if dPrev <= 0 then do
              _ <- STRef.write p errOffRef
              _ <- STRef.write b errByteRef
              void (STRef.write 6 errCodeRef)
            else do
              _ <- STArray.push p offs
              void (STRef.write (p + 1) posRef)
          else if b < 0 || b >= 0x80 then do
            _ <- STRef.write p errOffRef
            _ <- STRef.write b errByteRef
            void (STRef.write 6 errCodeRef)
          else
            void (STRef.write (p + 1) posRef)
    )

  ec <- STRef.read errCodeRef
  if ec /= 0 then do
    off <- STRef.read errOffRef
    eb <- STRef.read errByteRef
    let
      kind = case ec of
        1 -> InvalidUtf8
        2 -> UnexpectedEof
        3 -> UnescapedControlChar eb
        4 -> InvalidEscape
        5 -> MaxDepthExceeded
        _ -> UnexpectedByte eb
    pure (Left (ParseError { offset: off, kind }))
  else do
    inStr <- STRef.read inStrRef
    if inStr then
      pure (Left (ParseError { offset: len, kind: UnexpectedEof }))
    else do
      d <- STRef.read depthRef
      if d /= 0 then
        pure (Left (ParseError { offset: len, kind: UnclosedContainer }))
      else do
        frozen <- STArray.unsafeFreeze offs
        sc <- STRef.read strCountRef
        md <- STRef.read maxDepthRef
        pure (Right { offsets: frozen, stringCount: sc, maxDepth: md, byteLen: len })
