module Data.LZ4.Error
  ( LZ4Error(..)
  ) where

import Prelude

import Data.LZ4.Bits (u32ToHex)

-- | Structured error type for LZ4 block and frame decoding failures.
data LZ4Error
  = UnexpectedEOF String
  | InvalidOffset Int Int
  | OutputLimitExceeded Int Int
  | InvalidMagic Int
  | UnsupportedVersion Int
  | ReservedBitsSet String Int
  | InvalidBlockMaxSize Int
  | HeaderChecksumMismatch Int Int
  | BlockChecksumMismatch Int Int
  | ContentChecksumMismatch Int Int
  | ContentSizeMismatch Int Int
  | UnsupportedContentSize Int Int
  | BlockTooLarge Int Int
  | CorruptBlock String

derive instance eqLZ4Error :: Eq LZ4Error

instance showLZ4Error :: Show LZ4Error where
  show = case _ of
    UnexpectedEOF ctx -> "UnexpectedEOF: " <> ctx
    InvalidOffset off avail -> "InvalidOffset: offset=" <> show off <> " available=" <> show avail
    OutputLimitExceeded needed limit -> "OutputLimitExceeded: needed=" <> show needed <> " limit=" <> show limit
    InvalidMagic m -> "InvalidMagic: " <> show m
    UnsupportedVersion v -> "UnsupportedVersion: " <> show v
    ReservedBitsSet field val -> "ReservedBitsSet in " <> field <> ": " <> show val
    InvalidBlockMaxSize code -> "InvalidBlockMaxSize: code=" <> show code
    HeaderChecksumMismatch expected actual ->
      "HeaderChecksumMismatch: expected=" <> show expected <> " actual=" <> show actual
    BlockChecksumMismatch expected actual ->
      "BlockChecksumMismatch: expected=" <> show expected <> " actual=" <> show actual
    ContentChecksumMismatch expected actual ->
      "ContentChecksumMismatch: expected=" <> show expected <> " actual=" <> show actual
    ContentSizeMismatch expected actual ->
      "ContentSizeMismatch: expected=" <> show expected <> " actual=" <> show actual
    UnsupportedContentSize lo hi ->
      "UnsupportedContentSize: lower32=0x" <> u32ToHex lo <> " upper32=0x" <> u32ToHex hi
    BlockTooLarge size maxSize ->
      "BlockTooLarge: size=" <> show size <> " max=" <> show maxSize
    CorruptBlock msg -> "CorruptBlock: " <> msg
