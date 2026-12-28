module SimdJson.Tape
  ( tagRoot
  , tagObjStart
  , tagObjEnd
  , tagArrStart
  , tagArrEnd
  , tagKeySrc
  , tagKeyBuf
  , tagStrSrc
  , tagStrBuf
  , tagInt32
  , tagInt64
  , tagUint64
  , tagFloat
  , tagTrue
  , tagFalse
  , tagNull
  , tagOf
  , strLenOf
  , packStrTag
  , maxPackedStrLen
  , Tape(..)
  , TapeParser(..)
  , TapeView(..)
  , newTapeParser
  , newTapeParserWithCap
  , freezeTapeView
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
import Data.Int.Bits (shl, zshr, (.&.), (.|.))
import Partial.Unsafe (unsafePartial)

-- | 4-bit compact tape entry tags (0..15).
-- | For string/key entries (tags 5..8), bits 4..30 store the decoded UTF-8 byte
-- | length directly in the tag word (`tag .|. (byteLen << 4)`).
tagRoot :: Int
tagRoot = 0

tagObjStart :: Int
tagObjStart = 1

tagObjEnd :: Int
tagObjEnd = 2

tagArrStart :: Int
tagArrStart = 3

tagArrEnd :: Int
tagArrEnd = 4

tagKeySrc :: Int
tagKeySrc = 5

tagKeyBuf :: Int
tagKeyBuf = 6

tagStrSrc :: Int
tagStrSrc = 7

tagStrBuf :: Int
tagStrBuf = 8

tagInt32 :: Int
tagInt32 = 9

tagInt64 :: Int
tagInt64 = 10

tagUint64 :: Int
tagUint64 = 11

tagFloat :: Int
tagFloat = 12

tagTrue :: Int
tagTrue = 13

tagFalse :: Int
tagFalse = 14

tagNull :: Int
tagNull = 15

maxPackedStrLen :: Int
maxPackedStrLen = 134217727

tagOf :: Int -> Int
tagOf word = word .&. 15

strLenOf :: Int -> Int
strLenOf word = word `zshr` 4

packStrTag :: Int -> Int -> Int
packStrTag tag byteLen = tag .|. (byteLen `shl` 4)

-- | Immutable flat unboxed simdjson-style tape (zero boxed AST/ADT nodes per element).
newtype Tape = Tape
  { source :: Array Int
  , tapeTags :: Array Int
  , tapePayloads :: Array Int
  , tapeFloats :: Array Number
  , tapeInt64s :: Array Int
  , strBuf :: Array Int
  , tapeLen :: Int
  , floatLen :: Int
  , i64Len :: Int
  , strLen :: Int
  }

-- | Reusable flat-tape parser buffers inside ST (mirrors simdjson::dom::parser).
-- | Backing STArrays are allocated on first parse (or grown when a larger document arrives)
-- | and reused with zero per-parse allocations across subsequent `parseInto` calls.
newtype TapeParser r = TapeParser
  { tapeTagsRef :: STRef r (STArray r Int)
  , tapePayloadsRef :: STRef r (STArray r Int)
  , tapeFloatsRef :: STRef r (STArray r Number)
  , tapeInt64sRef :: STRef r (STArray r Int)
  , strBufRef :: STRef r (STArray r Int)
  , stackRef :: STRef r (STArray r Int)
  , stackCapRef :: STRef r Int
  , tapeAllocRef :: STRef r Int
  , floatAllocRef :: STRef r Int
  , i64AllocRef :: STRef r Int
  , strAllocRef :: STRef r Int
  }

-- | Zero-copy borrowed view into a `TapeParser r`'s active flat tape (valid until
-- | the next `parseInto` call on the same parser, statically scoped by region `r`).
newtype TapeView r = TapeView
  { source :: Array Int
  , tapeTags :: STArray r Int
  , tapePayloads :: STArray r Int
  , tapeFloats :: STArray r Number
  , tapeInt64s :: STArray r Int
  , strBuf :: STArray r Int
  , tapeLen :: Int
  , floatLen :: Int
  , i64Len :: Int
  , strLen :: Int
  }

-- | Allocate a fresh reusable `TapeParser` with default stack capacity (1028).
newTapeParser :: forall r. ST r (TapeParser r)
newTapeParser = newTapeParserWithCap 1028

-- | Allocate a reusable `TapeParser` with explicit initial stack capacity.
newTapeParserWithCap :: forall r. Int -> ST r (TapeParser r)
newTapeParserWithCap stackCap = do
  let cap = if stackCap < 64 then 64 else stackCap
  tapeTags <- STArray.new
  tapePayloads <- STArray.new
  tapeFloats <- STArray.new
  tapeInt64s <- STArray.new
  strBuf <- STArray.new
  stack <- STArray.unsafeThaw (Array.replicate cap 0)
  tapeTagsRef <- STRef.new tapeTags
  tapePayloadsRef <- STRef.new tapePayloads
  tapeFloatsRef <- STRef.new tapeFloats
  tapeInt64sRef <- STRef.new tapeInt64s
  strBufRef <- STRef.new strBuf
  stackRef <- STRef.new stack
  stackCapRef <- STRef.new cap
  tapeAllocRef <- STRef.new 0
  floatAllocRef <- STRef.new 0
  i64AllocRef <- STRef.new 0
  strAllocRef <- STRef.new 0
  pure $ TapeParser
    { tapeTagsRef
    , tapePayloadsRef
    , tapeFloatsRef
    , tapeInt64sRef
    , strBufRef
    , stackRef
    , stackCapRef
    , tapeAllocRef
    , floatAllocRef
    , i64AllocRef
    , strAllocRef
    }

-- | Copy the active window of a `TapeView r` into a persistent immutable `Tape`.
freezeTapeView :: forall r. TapeView r -> ST r Tape
freezeTapeView (TapeView tv) = do
  tagsOut <- STArray.new
  payloadsOut <- STArray.new
  ST.for 0 tv.tapeLen \i -> do
    t <- unsafePartial (STArrayP.peek i tv.tapeTags)
    p <- unsafePartial (STArrayP.peek i tv.tapePayloads)
    _ <- STArray.push t tagsOut
    void (STArray.push p payloadsOut)
  floatsOut <- STArray.new
  ST.for 0 tv.floatLen \i -> do
    f <- unsafePartial (STArrayP.peek i tv.tapeFloats)
    void (STArray.push f floatsOut)
  i64Out <- STArray.new
  ST.for 0 tv.i64Len \i -> do
    v <- unsafePartial (STArrayP.peek i tv.tapeInt64s)
    void (STArray.push v i64Out)
  strOut <- STArray.new
  ST.for 0 tv.strLen \i -> do
    b <- unsafePartial (STArrayP.peek i tv.strBuf)
    void (STArray.push b strOut)
  tapeTags <- STArray.unsafeFreeze tagsOut
  tapePayloads <- STArray.unsafeFreeze payloadsOut
  tapeFloats <- STArray.unsafeFreeze floatsOut
  tapeInt64s <- STArray.unsafeFreeze i64Out
  strBuf <- STArray.unsafeFreeze strOut
  pure $ Tape
    { source: tv.source
    , tapeTags
    , tapePayloads
    , tapeFloats
    , tapeInt64s
    , strBuf
    , tapeLen: tv.tapeLen
    , floatLen: tv.floatLen
    , i64Len: tv.i64Len
    , strLen: tv.strLen
    }
