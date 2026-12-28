module Ajv.TapeData
  ( DocCold
  , JDoc(..)
  , DocBatch(..)
  , toDocBatch
  , toJDoc
  , fromJDoc
  , fromJDocAt
  , evalTapeGeneral
  , tapeEqJValueComplex
  , validateTapeUniqueLarge
  , evalTapePropNameSlow
  , evalTapeStrPatSlow
  , evalTapeKeyPatSlow
  ) where

import Prelude

import Ajv.Json (JValue(..), computeStrW0, countCodePoints, jsonEq, packAsciiStringWords)
import Ajv.Regex (matchRegexKey, matchRegexPacked)
import Ajv.Schema (VmPools)
import Ajv.Validate (checkUniqueItems, validateGeneralAt, validatePc)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.String.CodeUnits as CodeUnits
import Partial.Unsafe (unsafePartial)

-- ============================================================================
-- Flat Unboxed Int32 JSON Tape Representation & Cold Fallback Helpers
--
-- Keeping all JDoc/JValue construction and slow fallback helpers in this
-- separate module ensures the hot validator in `Ajv.Tape` performs ZERO heap
-- allocations and never receives a region-slab parameter in AOT backends.
-- ============================================================================

type DocCold =
  { strs :: Array String
  , nums :: Array Number
  }

newtype JDoc = JDoc
  { buf :: Array Int
  , cold :: DocCold
  , root :: Int
  }

newtype DocBatch = DocBatch
  { buf :: Array Int
  , cold :: DocCold
  , roots :: Array Int
  }

-- | Flatten an array of canonical JValues into a single contiguous Int32 tape arena
-- | (`buf = all tapes ++ all packed byte words`) with shared cold string/number pools.
toDocBatch :: Array JValue -> DocBatch
toDocBatch docs = ST.run do
  tapeMut <- STArray.new
  bytesMut <- STArray.new
  patchIdxMut <- STArray.new
  patchValMut <- STArray.new
  strsMut <- STArray.new
  numsMut <- STArray.new
  rootsMut <- STArray.new
  let env = { tapeMut, bytesMut, patchIdxMut, patchValMut, strsMut, numsMut }
  let n = Array.length docs
  ST.for 0 n \i -> do
    rTi <- writeNode env (unsafePartial (Array.unsafeIndex docs i))
    void (STArray.push rTi rootsMut)
  tapeLen <- STArray.length tapeMut
  bytesArr <- STArray.unsafeFreeze bytesMut
  let bytesLen = Array.length bytesArr
  ST.for 0 bytesLen \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex bytesArr i)) tapeMut)
  pIdxs <- STArray.unsafeFreeze patchIdxMut
  pVals <- STArray.unsafeFreeze patchValMut
  let pLen = Array.length pIdxs
  ST.for 0 pLen \i ->
    void (STArray.poke (unsafePartial (Array.unsafeIndex pIdxs i)) (unsafePartial (Array.unsafeIndex pVals i) + tapeLen) tapeMut)
  buf <- STArray.unsafeFreeze tapeMut
  strs <- STArray.unsafeFreeze strsMut
  nums <- STArray.unsafeFreeze numsMut
  roots <- STArray.unsafeFreeze rootsMut
  pure (DocBatch { buf, cold: { strs, nums }, roots })

type BuildEnv r =
  { tapeMut :: STArray r Int
  , bytesMut :: STArray r Int
  , patchIdxMut :: STArray r Int
  , patchValMut :: STArray r Int
  , strsMut :: STArray r String
  , numsMut :: STArray r Number
  }

-- | Flatten any canonical JValue into a single contiguous unboxed Int32 JDoc buffer
-- | (`buf = tape ++ bytes`, with all byte-word offsets pre-relocated by `+ tapeLen`).
toJDoc :: JValue -> JDoc
toJDoc root = ST.run do
  tapeMut <- STArray.new
  bytesMut <- STArray.new
  patchIdxMut <- STArray.new
  patchValMut <- STArray.new
  strsMut <- STArray.new
  numsMut <- STArray.new
  let env = { tapeMut, bytesMut, patchIdxMut, patchValMut, strsMut, numsMut }
  rootTi <- writeNode env root
  tapeLen <- STArray.length tapeMut
  bytesArr <- STArray.unsafeFreeze bytesMut
  let bytesLen = Array.length bytesArr
  ST.for 0 bytesLen \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex bytesArr i)) tapeMut)
  pIdxs <- STArray.unsafeFreeze patchIdxMut
  pVals <- STArray.unsafeFreeze patchValMut
  let pLen = Array.length pIdxs
  ST.for 0 pLen \i ->
    void (STArray.poke (unsafePartial (Array.unsafeIndex pIdxs i)) (unsafePartial (Array.unsafeIndex pVals i) + tapeLen) tapeMut)
  buf <- STArray.unsafeFreeze tapeMut
  strs <- STArray.unsafeFreeze strsMut
  nums <- STArray.unsafeFreeze numsMut
  pure (JDoc { buf, cold: { strs, nums }, root: rootTi })

writeNode :: forall r. BuildEnv r -> JValue -> ST.ST r Int
writeNode env val = do
  ti <- STArray.length env.tapeMut
  case val of
    JNull -> do
      void (STArray.push 0 env.tapeMut)
      pure ti
    JBool b -> do
      void (STArray.push 1 env.tapeMut)
      void (STArray.push (if b then 1 else 0) env.tapeMut)
      pure ti
    JInt n -> do
      void (STArray.push 2 env.tapeMut)
      void (STArray.push n env.tapeMut)
      pure ti
    JNumber x -> do
      numIdx <- STArray.length env.numsMut
      void (STArray.push x env.numsMut)
      void (STArray.push 3 env.tapeMut)
      void (STArray.push numIdx env.tapeMut)
      pure ti
    JString s cpLen w0 pw -> do
      strIdx <- STArray.length env.strsMut
      void (STArray.push s env.strsMut)
      pwOff <- STArray.length env.bytesMut
      let pwLen = Array.length pw
      ST.for 0 pwLen \i ->
        void (STArray.push (unsafePartial (Array.unsafeIndex pw i)) env.bytesMut)
      void (STArray.push 4 env.tapeMut)
      void (STArray.push strIdx env.tapeMut)
      void (STArray.push cpLen env.tapeMut)
      void (STArray.push w0 env.tapeMut)
      void (STArray.push pwOff env.tapeMut)
      void (STArray.push pwLen env.tapeMut)
      void (STArray.push (ti + 4) env.patchIdxMut)
      void (STArray.push pwOff env.patchValMut)
      pure ti
    JArray xs -> do
      let n = Array.length xs
      void (STArray.push 5 env.tapeMut)
      void (STArray.push n env.tapeMut)
      let elemBase = ti + 2
      ST.for 0 n \_ -> void (STArray.push 0 env.tapeMut)
      ST.for 0 n \i -> do
        childTi <- writeNode env (unsafePartial (Array.unsafeIndex xs i))
        void (STArray.poke (elemBase + i) childTi env.tapeMut)
      pure ti
    JObject ks vs kw -> do
      let n = Array.length ks
      kwOff <- STArray.length env.bytesMut
      let kwLen = Array.length kw
      ST.for 0 kwLen \i ->
        void (STArray.push (unsafePartial (Array.unsafeIndex kw i)) env.bytesMut)
      void (STArray.push 6 env.tapeMut)
      void (STArray.push n env.tapeMut)
      void (STArray.push kwOff env.tapeMut)
      void (STArray.push kwLen env.tapeMut)
      void (STArray.push (ti + 2) env.patchIdxMut)
      void (STArray.push kwOff env.patchValMut)
      let kvBase = ti + 4
      ST.for 0 n \i -> do
        let kStr = unsafePartial (Array.unsafeIndex ks i)
        kIdx <- STArray.length env.strsMut
        void (STArray.push kStr env.strsMut)
        let kpw = packAsciiStringWords kStr
        let kpwLen = Array.length kpw
        kPwOff <- STArray.length env.bytesMut
        ST.for 0 kpwLen \j ->
          void (STArray.push (unsafePartial (Array.unsafeIndex kpw j)) env.bytesMut)
        let kLen = if kpwLen > 0 then CodeUnits.length kStr else if kStr == "" then 0 else (-1)
        let kW0 = if kpwLen > 0 then unsafePartial (Array.unsafeIndex kpw 0) else (-2)
        void (STArray.push kIdx env.tapeMut)
        void (STArray.push 0 env.tapeMut)
        void (STArray.push kLen env.tapeMut)
        void (STArray.push kW0 env.tapeMut)
        void (STArray.push kPwOff env.tapeMut)
        void (STArray.push (kvBase + i * 5 + 4) env.patchIdxMut)
        void (STArray.push kPwOff env.patchValMut)
      ST.for 0 n \i -> do
        childTi <- writeNode env (unsafePartial (Array.unsafeIndex vs i))
        void (STArray.poke (kvBase + i * 5 + 1) childTi env.tapeMut)
      pure ti

-- | Reconstruct a JValue from a JDoc (cold path only).
fromJDoc :: JDoc -> JValue
fromJDoc (JDoc d) = fromJDocAt d.buf d.cold d.root

fromJDocAt :: Array Int -> DocCold -> Int -> JValue
fromJDocAt buf dCold ti =
  case unsafePartial (Array.unsafeIndex buf ti) of
    0 -> JNull
    1 -> JBool (unsafePartial (Array.unsafeIndex buf (ti + 1)) /= 0)
    2 -> JInt (unsafePartial (Array.unsafeIndex buf (ti + 1)))
    3 -> JNumber (unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (ti + 1)))))
    4 ->
      let
        s = unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (ti + 1))))
        cpLen = unsafePartial (Array.unsafeIndex buf (ti + 2))
        w0 = unsafePartial (Array.unsafeIndex buf (ti + 3))
        pwOff = unsafePartial (Array.unsafeIndex buf (ti + 4))
        pwLen = unsafePartial (Array.unsafeIndex buf (ti + 5))
        pw = if pwLen > 0 then Array.slice pwOff (pwOff + pwLen) buf else []
      in JString s cpLen w0 pw
    5 ->
      let
        n = unsafePartial (Array.unsafeIndex buf (ti + 1))
        elemBase = ti + 2
      in JArray (ST.run do
           out <- STArray.new
           ST.for 0 n \i ->
             void (STArray.push (fromJDocAt buf dCold (unsafePartial (Array.unsafeIndex buf (elemBase + i)))) out)
           STArray.unsafeFreeze out)
    _ ->
      let
        n = unsafePartial (Array.unsafeIndex buf (ti + 1))
        kwOff = unsafePartial (Array.unsafeIndex buf (ti + 2))
        kwLen = unsafePartial (Array.unsafeIndex buf (ti + 3))
        kvBase = ti + 4
        kw = if kwLen > 0 then Array.slice kwOff (kwOff + kwLen) buf else []
      in ST.run do
           ksMut <- STArray.new
           vsMut <- STArray.new
           ST.for 0 n \i -> do
             let kIdx = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5))
             let vTi = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))
             void (STArray.push (unsafePartial (Array.unsafeIndex dCold.strs kIdx)) ksMut)
             void (STArray.push (fromJDocAt buf dCold vTi) vsMut)
           ks <- STArray.unsafeFreeze ksMut
           vs <- STArray.unsafeFreeze vsMut
           pure (JObject ks vs kw)

-- ============================================================================
-- Cold Boolean-Returning Fallback Wrappers (prevent heap values escaping into Ajv.Tape)
-- ============================================================================

evalTapeGeneral :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
evalTapeGeneral ops pools buf dCold gIdx ti =
  validateGeneralAt ops pools gIdx (fromJDocAt buf dCold ti)

tapeEqJValueComplex :: Array Int -> DocCold -> Int -> JValue -> Boolean
tapeEqJValueComplex buf dCold ti expected =
  jsonEq (fromJDocAt buf dCold ti) expected

validateTapeUniqueLarge :: Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeUniqueLarge buf dCold elemBase n =
  let
    xs = ST.run do
      out <- STArray.new
      ST.for 0 n \i ->
        void (STArray.push (fromJDocAt buf dCold (unsafePartial (Array.unsafeIndex buf (elemBase + i)))) out)
      STArray.unsafeFreeze out
  in checkUniqueItems xs n

evalTapePropNameSlow :: Array Int -> VmPools -> DocCold -> Int -> Int -> Boolean
evalTapePropNameSlow ops pools dCold pnPc kIdx =
  let
    okStr = unsafePartial (Array.unsafeIndex dCold.strs kIdx)
    okLen = countCodePoints okStr
    w0 = computeStrW0 okStr okLen
  in validatePc ops pools.strPool pools pnPc (JString okStr okLen w0 [])

evalTapeStrPatSlow :: VmPools -> DocCold -> Int -> Int -> Int -> Boolean
evalTapeStrPatSlow pools dCold rxIdx strIdx cpLen =
  let
    rx = unsafePartial (Array.unsafeIndex pools.rxPool rxIdx)
    s = unsafePartial (Array.unsafeIndex dCold.strs strIdx)
  in matchRegexPacked rx s cpLen []

evalTapeKeyPatSlow :: VmPools -> DocCold -> Int -> Int -> Boolean
evalTapeKeyPatSlow pools dCold rxIdx kIdx =
  let
    rx = unsafePartial (Array.unsafeIndex pools.rxPool rxIdx)
    s = unsafePartial (Array.unsafeIndex dCold.strs kIdx)
  in matchRegexKey rx s
