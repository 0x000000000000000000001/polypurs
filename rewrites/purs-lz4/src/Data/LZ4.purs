module Data.LZ4
  ( module Data.LZ4.Error
  , module Data.LZ4.XXHash32
  , module Data.LZ4.Block
  , module Data.LZ4.Frame
  ) where

import Data.LZ4.Block (compressBlock, compressBlockHC, compressBlockHCWithDict, compressBlockWithDict, decompressBlock, decompressBlockWithDict, lastLiterals, maxDistance, mfLimit, minMatch)
import Data.LZ4.Error (LZ4Error(..))
import Data.LZ4.Frame (BlockMaxSize(..), FrameInfo, FrameOptions, blockMaxSizeBytes, blockMaxSizeCode, compressFrame, compressFrameWith, decompressFrame, decompressFrameWithDict, decompressFrameWithDictAndLimit, decompressFrameWithLimit, defaultFrameOptions, inspectFrameHeader, lz4FrameMagic)
import Data.LZ4.XXHash32 (XXH32State, digest, newState, prime32_1, prime32_2, prime32_3, prime32_4, prime32_5, update, updateSTSlice, updateSlice, xxh32, xxh32Slice)
