module Codec.Deflate.Types
  ( DeflateError(..)
  , BlockMode(..)
  , DeflateOptions
  , defaultOptions
  , Format(..)
  ) where

import Prelude

-- | Structured errors returned by RFC 1951 (DEFLATE), RFC 1950 (zlib),
-- | and RFC 1952 (gzip) decoders.
data DeflateError
  = UnexpectedEOF String
  | InvalidBlockType Int
  | StoredLengthMismatch Int Int
  | InvalidHuffmanTree String
  | InvalidHuffmanCode Int
  | InvalidSymbol Int
  | InvalidDistance Int Int
  | InvalidHeader String
  | ChecksumMismatch { expected :: Int, actual :: Int }
  | LengthMismatch { expected :: Int, actual :: Int }
  | TrailingData Int
  | OutputLimitExceeded { maxBytes :: Int, attempted :: Int }

derive instance eqDeflateError :: Eq DeflateError

instance showDeflateError :: Show DeflateError where
  show = case _ of
    UnexpectedEOF ctx ->
      "UnexpectedEOF(" <> ctx <> ")"
    InvalidBlockType btype ->
      "InvalidBlockType(" <> show btype <> ")"
    StoredLengthMismatch len nlen ->
      "StoredLengthMismatch(len=" <> show len <> ", nlen=" <> show nlen <> ")"
    InvalidHuffmanTree msg ->
      "InvalidHuffmanTree(" <> msg <> ")"
    InvalidHuffmanCode bits ->
      "InvalidHuffmanCode(" <> show bits <> ")"
    InvalidSymbol sym ->
      "InvalidSymbol(" <> show sym <> ")"
    InvalidDistance dist outLen ->
      "InvalidDistance(dist=" <> show dist <> ", outLen=" <> show outLen <> ")"
    InvalidHeader msg ->
      "InvalidHeader(" <> msg <> ")"
    ChecksumMismatch r ->
      "ChecksumMismatch(expected=" <> show r.expected <> ", actual=" <> show r.actual <> ")"
    LengthMismatch r ->
      "LengthMismatch(expected=" <> show r.expected <> ", actual=" <> show r.actual <> ")"
    TrailingData n ->
      "TrailingData(" <> show n <> " bytes)"
    OutputLimitExceeded r ->
      "OutputLimitExceeded(maxBytes=" <> show r.maxBytes <> ", attempted=" <> show r.attempted <> ")"

-- | Block type selection policy for the DEFLATE encoder.
data BlockMode
  = AutoBlock
  | ForceStored
  | ForceFixed
  | ForceDynamic

derive instance eqBlockMode :: Eq BlockMode

instance showBlockMode :: Show BlockMode where
  show = case _ of
    AutoBlock -> "AutoBlock"
    ForceStored -> "ForceStored"
    ForceFixed -> "ForceFixed"
    ForceDynamic -> "ForceDynamic"

-- | Encoder configuration. Level is clamped to 0..6.
type DeflateOptions =
  { level :: Int
  , blockMode :: BlockMode
  }

defaultOptions :: DeflateOptions
defaultOptions =
  { level: 6
  , blockMode: AutoBlock
  }

-- | Container format for CLI and dispatch helpers.
data Format
  = RawDeflate
  | Zlib
  | Gzip

derive instance eqFormat :: Eq Format

instance showFormat :: Show Format where
  show = case _ of
    RawDeflate -> "raw"
    Zlib -> "zlib"
    Gzip -> "gzip"
