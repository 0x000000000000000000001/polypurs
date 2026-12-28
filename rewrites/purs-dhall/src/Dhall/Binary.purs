-- | Canonical RFC 8949 + `dhall-lang` CBOR binary encoder and SHA-256 semantic
-- | hasher matching `dhall-haskell` (`Dhall.Binary.encodeExpression` and
-- | `Dhall.Import.hashExpressionToCode`) bit-for-bit.
module Dhall.Binary
  ( encodeExpression
  , hashExpression
  , encodeUtf8
  , encodeDoubleBytes
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Enum (fromEnum)
import Data.Int as Int
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String.CodePoints as SCP
import Data.Tuple (Tuple(..))
import Dhall.BigNat (DhallInt(..), Nat(..), intIsNeg, intMinusOneMinus, natToBigEndianBytes)
import Dhall.Sha256 (sha256Hex)
import Dhall.Syntax
  ( Chunks(..)
  , Const(..)
  , DhallDouble(..)
  , Expr(..)
  , Var(..)
  , WithComponent(..)
  , isNaN'
  , isNegZero
  , multiLet
  , unApply
  )

-- | Encode a `String` into UTF-8 bytes (pure, handles full Unicode).
encodeUtf8 :: String -> Array Int
encodeUtf8 s = ST.run do
  out <- STArray.new
  let cps = SCP.toCodePointArray s
  let len = Array.length cps
  let
    go i
      | i >= len = STArray.unsafeFreeze out
      | otherwise = case Array.index cps i of
          Nothing -> go (i + 1)
          Just cp -> do
            let n = fromEnum cp
            if n <= 0x7F then do
              _ <- STArray.push n out
              pure unit
            else if n <= 0x7FF then do
              _ <- STArray.push (0xC0 .|. (zshr n 6)) out
              _ <- STArray.push (0x80 .|. (n .&. 0x3F)) out
              pure unit
            else if n <= 0xFFFF then do
              _ <- STArray.push (0xE0 .|. (zshr n 12)) out
              _ <- STArray.push (0x80 .|. ((zshr n 6) .&. 0x3F)) out
              _ <- STArray.push (0x80 .|. (n .&. 0x3F)) out
              pure unit
            else do
              _ <- STArray.push (0xF0 .|. (zshr n 18)) out
              _ <- STArray.push (0x80 .|. ((zshr n 12) .&. 0x3F)) out
              _ <- STArray.push (0x80 .|. ((zshr n 6) .&. 0x3F)) out
              _ <- STArray.push (0x80 .|. (n .&. 0x3F)) out
              pure unit
            go (i + 1)
  go 0

-- CBOR low-level emitter into an STArray of byte ints

pushByte :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
pushByte out b = void (STArray.push (b .&. 0xFF) out)

pushBytes :: forall r. STArray.STArray r Int -> Array Int -> ST.ST r Unit
pushBytes out bs = go 0 (Array.length bs)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index bs i of
        Just b -> do
          pushByte out b
          go (i + 1) len
        Nothing -> pure unit

-- Emit CBOR header for major type (0..7) and non-negative Int argument n >= 0.
emitHeaderInt :: forall r. STArray.STArray r Int -> Int -> Int -> ST.ST r Unit
emitHeaderInt out major n =
  let mt = major `shl` 5
  in
    if n < 24 then
      pushByte out (mt .|. n)
    else if n <= 0xFF then do
      pushByte out (mt .|. 24)
      pushByte out n
    else if n <= 0xFFFF then do
      pushByte out (mt .|. 25)
      pushByte out (zshr n 8)
      pushByte out n
    else do
      pushByte out (mt .|. 26)
      pushByte out (zshr n 24)
      pushByte out (zshr n 16)
      pushByte out (zshr n 8)
      pushByte out n

emitNull :: forall r. STArray.STArray r Int -> ST.ST r Unit
emitNull out = pushByte out 0xF6

emitBool :: forall r. STArray.STArray r Int -> Boolean -> ST.ST r Unit
emitBool out b = pushByte out (if b then 0xF5 else 0xF4)

emitUInt :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
emitUInt out n = emitHeaderInt out 0 n

emitListLen :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
emitListLen out n = emitHeaderInt out 4 n

emitMapLen :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
emitMapLen out n = emitHeaderInt out 5 n

emitString :: forall r. STArray.STArray r Int -> String -> ST.ST r Unit
emitString out s = do
  let bs = encodeUtf8 s
  emitHeaderInt out 3 (Array.length bs)
  pushBytes out bs

emitNat :: forall r. STArray.STArray r Int -> Nat -> ST.ST r Unit
emitNat out (NatSmall n) = emitHeaderInt out 0 n
emitNat out n = emitBigMajor out 0 2 (natToBigEndianBytes n)

emitDhallInt :: forall r. STArray.STArray r Int -> DhallInt -> ST.ST r Unit
emitDhallInt out (IntSmall n)
  | n >= 0 = emitHeaderInt out 0 n
  | otherwise = emitHeaderInt out 1 (negate n - 1)
emitDhallInt out di
  | intIsNeg di =
      let m = intMinusOneMinus di
      in case m of
        NatSmall k -> emitHeaderInt out 1 k
        _ -> emitBigMajor out 1 3 (natToBigEndianBytes m)
  | otherwise =
      case di of
        IntBig _ ls -> emitBigMajor out 0 2 (natToBigEndianBytes (NatBig ls))
        IntSmall k -> emitHeaderInt out 0 k

emitBigMajor :: forall r. STArray.STArray r Int -> Int -> Int -> Array Int -> ST.ST r Unit
emitBigMajor out major bignumTag bytes =
  let
    len = Array.length bytes
    mt = major `shl` 5
  in
    if len <= 4 then do
      pushByte out (mt .|. 26)
      pushZeros out (4 - len)
      pushBytes out bytes
    else if len <= 8 then do
      pushByte out (mt .|. 27)
      pushZeros out (8 - len)
      pushBytes out bytes
    else do
      -- CBOR tag 2 (positive bignum) or tag 3 (negative bignum)
      pushByte out (0xC0 .|. bignumTag)
      emitHeaderInt out 2 len
      pushBytes out bytes

pushZeros :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
pushZeros out n
  | n <= 0 = pure unit
  | otherwise = do
      pushByte out 0
      pushZeros out (n - 1)

-- | Encode a Double using RFC 8949 / Dhall canonical preferred float encoding
-- | (float16 if exact, else float32 if exact, else float64), matching
-- | `Dhall.Binary.encodeExpressionInternal`.
encodeDoubleBytes :: Number -> Array Int
encodeDoubleBytes x
  | isNaN' x =
      -- RFC 8949 / dhall-lang canonical quiet NaN is half-precision 0xF9 0x7E 0x00.
      [ 0xF9, 0x7E, 0x00 ]
  | x == Number.infinity =
      [ 0xF9, 0x7C, 0x00 ]
  | x == negate Number.infinity =
      [ 0xF9, 0xFC, 0x00 ]
  | x == 0.0 =
      if isNegZero x then [ 0xF9, 0x80, 0x00 ] else [ 0xF9, 0x00, 0x00 ]
  | otherwise =
      let
        sign = if x < 0.0 then 1 else 0
        ax = if x < 0.0 then negate x else x
        dec = decomposeFloat64 ax
        e = dec.exp
        hi20 = dec.hi20
        mid16 = dec.mid16
        lo16 = dec.lo16
      in
        -- Try float16 normal: -14 <= e <= 15, bottom 42 mantissa bits == 0
        if e >= (-14) && e <= 15 && (hi20 .&. 0x3FF) == 0 && mid16 == 0 && lo16 == 0 then
          let
            hExp = e + 15
            hMant = zshr hi20 10
            h16 = (sign `shl` 15) .|. (hExp `shl` 10) .|. hMant
          in
            [ 0xF9, (zshr h16 8) .&. 0xFF, h16 .&. 0xFF ]
        -- Try float16 subnormal: -24 <= e <= -15
        else if e >= (-24) && e <= (-15) && mid16 == 0 && lo16 == 0 then
          let
            shiftAmt = (-14) - e -- 1..10
            full21 = (1 `shl` 20) .|. hi20
            lowShift = 10 + shiftAmt
            lowMask = (1 `shl` lowShift) - 1
          in
            if (full21 .&. lowMask) == 0 then
              let
                hMant = zshr full21 lowShift
                h16 = (sign `shl` 15) .|. hMant
              in
                [ 0xF9, (zshr h16 8) .&. 0xFF, h16 .&. 0xFF ]
            else
              encodeFloat32Or64 sign e hi20 mid16 lo16
        else
          encodeFloat32Or64 sign e hi20 mid16 lo16

encodeFloat32Or64 :: Int -> Int -> Int -> Int -> Int -> Array Int
encodeFloat32Or64 sign e hi20 mid16 lo16 =
  -- Try float32 normal: -126 <= e <= 127, bottom 29 mantissa bits == 0
  if e >= (-126) && e <= 127 && (mid16 .&. 0x1FFF) == 0 && lo16 == 0 then
    let
      fExp = e + 127
      fMant = (hi20 `shl` 3) .|. (zshr mid16 13)
      f32 = (sign `shl` 31) .|. (fExp `shl` 23) .|. fMant
    in
      [ 0xFA
      , (zshr f32 24) .&. 0xFF
      , (zshr f32 16) .&. 0xFF
      , (zshr f32 8) .&. 0xFF
      , f32 .&. 0xFF
      ]
  -- Try float32 subnormal: -149 <= e <= -127
  else if e >= (-149) && e <= (-127) && lo16 == 0 then
    let
      shiftAmt = (-126) - e -- 1..23
      -- Full top 24 bits of (1.mantissa) are in (1 << 23) | (hi20 << 3) | (mid16 >>> 13)
      remLow13 = mid16 .&. 0x1FFF
      full24 = (1 `shl` 23) .|. (hi20 `shl` 3) .|. (zshr mid16 13)
      dropMask = (1 `shl` shiftAmt) - 1
    in
      if remLow13 == 0 && (full24 .&. dropMask) == 0 then
        let
          fMant = zshr full24 shiftAmt
          f32 = (sign `shl` 31) .|. fMant
        in
          [ 0xFA
          , (zshr f32 24) .&. 0xFF
          , (zshr f32 16) .&. 0xFF
          , (zshr f32 8) .&. 0xFF
          , f32 .&. 0xFF
          ]
      else
        encodeFloat64Bits sign e hi20 mid16 lo16
  else
    encodeFloat64Bits sign e hi20 mid16 lo16

encodeFloat64Bits :: Int -> Int -> Int -> Int -> Int -> Array Int
encodeFloat64Bits sign e hi20 mid16 lo16 =
  if e < (-1022) then
    -- Float64 subnormal: biased exponent = 0
    -- Re-extract relative to 2^-1022
    let
      -- Since e < -1022, decomposeFloat64 already returns raw subnormal fields
      -- when exp == -1023!
      wHi = (sign `shl` 31) .|. hi20
      wLo = (mid16 `shl` 16) .|. lo16
    in
      [ 0xFB
      , (zshr wHi 24) .&. 0xFF
      , (zshr wHi 16) .&. 0xFF
      , (zshr wHi 8) .&. 0xFF
      , wHi .&. 0xFF
      , (zshr wLo 24) .&. 0xFF
      , (zshr wLo 16) .&. 0xFF
      , (zshr wLo 8) .&. 0xFF
      , wLo .&. 0xFF
      ]
  else
    let
      bExp = e + 1023
      wHi = (sign `shl` 31) .|. (bExp `shl` 20) .|. hi20
      wLo = (mid16 `shl` 16) .|. lo16
    in
      [ 0xFB
      , (zshr wHi 24) .&. 0xFF
      , (zshr wHi 16) .&. 0xFF
      , (zshr wHi 8) .&. 0xFF
      , wHi .&. 0xFF
      , (zshr wLo 24) .&. 0xFF
      , (zshr wLo 16) .&. 0xFF
      , (zshr wLo 8) .&. 0xFF
      , wLo .&. 0xFF
      ]

-- Exact power of two scaling via repeated squaring / halving? Number.pow 2.0 e
-- is exact in IEEE-754 for -1022 <= e <= 1023.
decomposeFloat64 :: Number -> { exp :: Int, hi20 :: Int, mid16 :: Int, lo16 :: Int }
decomposeFloat64 ax =
  let
    minNormal = Number.pow 2.0 (-1022.0)
  in
    if ax < minNormal then
      -- Float64 subnormal: ax = (hi20 * 2^32 + mid16 * 2^16 + lo16) * 2^-1074
      let
        scaled = ax * Number.pow 2.0 1022.0 -- in (0, 1)
        p20 = scaled * 1048576.0
        hi20 = Int.floor p20
        r1 = (p20 - Int.toNumber hi20) * 65536.0
        mid16 = Int.floor r1
        r2 = (r1 - Int.toNumber mid16) * 65536.0
        lo16 = Int.round r2
      in
        { exp: -1023, hi20, mid16, lo16 }
    else
      let
        e0 = Int.floor (Number.log ax / Number.ln2)
        eClamped = if e0 > 1023 then 1023 else if e0 < (-1022) then (-1022) else e0
        adj = adjustExp ax eClamped
        frac = adj.m - 1.0
        p20 = frac * 1048576.0
        hi20 = Int.floor p20
        r1 = (p20 - Int.toNumber hi20) * 65536.0
        mid16 = Int.floor r1
        r2 = (r1 - Int.toNumber mid16) * 65536.0
        lo16 = Int.round r2
      in
        { exp: adj.e, hi20, mid16, lo16 }

adjustExp :: Number -> Int -> { e :: Int, m :: Number }
adjustExp ax e =
  let
    scale = Number.pow 2.0 (Int.toNumber e)
    m = ax / scale
  in
    if m >= 2.0 then adjustExp ax (e + 1)
    else if m < 1.0 && e > (-1022) then adjustExp ax (e - 1)
    else { e, m }

-- | Canonical CBOR serialization of a Dhall expression matching `Dhall.Binary.encodeExpression`.
encodeExpression :: Expr -> Array Int
encodeExpression expr = ST.run do
  out <- STArray.new
  emitExpr out expr
  STArray.unsafeFreeze out

emitExpr :: forall r. STArray.STArray r Int -> Expr -> ST.ST r Unit
emitExpr out expr = case expr of
  Var (V "_" n) ->
    emitUInt out n
  Var (V x n) -> do
    emitListLen out 2
    emitString out x
    emitUInt out n

  -- Builtins (encoded as UTF-8 text strings)
  NaturalBuild -> emitString out "Natural/build"
  NaturalFold -> emitString out "Natural/fold"
  NaturalIsZero -> emitString out "Natural/isZero"
  NaturalEven -> emitString out "Natural/even"
  NaturalOdd -> emitString out "Natural/odd"
  NaturalToInteger -> emitString out "Natural/toInteger"
  NaturalShow -> emitString out "Natural/show"
  NaturalSubtract -> emitString out "Natural/subtract"
  IntegerToDouble -> emitString out "Integer/toDouble"
  IntegerClamp -> emitString out "Integer/clamp"
  IntegerNegate -> emitString out "Integer/negate"
  IntegerShow -> emitString out "Integer/show"
  DoubleShow -> emitString out "Double/show"
  ListBuild -> emitString out "List/build"
  ListFold -> emitString out "List/fold"
  ListLength -> emitString out "List/length"
  ListHead -> emitString out "List/head"
  ListLast -> emitString out "List/last"
  ListIndexed -> emitString out "List/indexed"
  ListReverse -> emitString out "List/reverse"
  Bool -> emitString out "Bool"
  Optional -> emitString out "Optional"
  None -> emitString out "None"
  Natural -> emitString out "Natural"
  Integer -> emitString out "Integer"
  Double -> emitString out "Double"
  Text -> emitString out "Text"
  TextReplace -> emitString out "Text/replace"
  TextShow -> emitString out "Text/show"
  List -> emitString out "List"
  Const Type -> emitString out "Type"
  Const Kind -> emitString out "Kind"
  Const Sort -> emitString out "Sort"

  App _ _ -> do
    let u = unApply expr
    emitListLen out (2 + Array.length u.args)
    emitUInt out 0
    emitExpr out u.fn
    emitExprArray out u.args

  Lam "_" typ body -> do
    emitListLen out 3
    emitUInt out 1
    emitExpr out typ
    emitExpr out body
  Lam x typ body -> do
    emitListLen out 4
    emitUInt out 1
    emitString out x
    emitExpr out typ
    emitExpr out body

  Pi "_" typ body -> do
    emitListLen out 3
    emitUInt out 2
    emitExpr out typ
    emitExpr out body
  Pi x typ body -> do
    emitListLen out 4
    emitUInt out 2
    emitString out x
    emitExpr out typ
    emitExpr out body

  -- Operators: [3, opCode, l, r]
  BoolOr l r -> emitOp out 0 l r
  BoolAnd l r -> emitOp out 1 l r
  BoolEQ l r -> emitOp out 2 l r
  BoolNE l r -> emitOp out 3 l r
  NaturalPlus l r -> emitOp out 4 l r
  NaturalTimes l r -> emitOp out 5 l r
  TextAppend l r -> emitOp out 6 l r
  ListAppend l r -> emitOp out 7 l r
  Combine _ l r -> emitOp out 8 l r
  Prefer l r -> emitOp out 9 l r
  CombineTypes l r -> emitOp out 10 l r
  ImportAlt l r -> emitOp out 11 l r
  Equivalent l r -> emitOp out 12 l r
  RecordCompletion l r -> emitOp out 13 l r

  ListLit mTyp xs
    | Array.null xs ->
        case mTyp of
          Nothing -> do
            emitListLen out 2
            emitUInt out 4
            emitNull out
          Just (App List t) -> do
            emitListLen out 2
            emitUInt out 4
            emitExpr out t
          Just t -> do
            emitListLen out 2
            emitUInt out 28
            emitExpr out t
    | otherwise -> do
        emitListLen out (2 + Array.length xs)
        emitUInt out 4
        emitNull out
        emitExprArray out xs

  Some t -> do
    emitListLen out 3
    emitUInt out 5
    emitNull out
    emitExpr out t

  Merge t u Nothing -> do
    emitListLen out 3
    emitUInt out 6
    emitExpr out t
    emitExpr out u
  Merge t u (Just typ) -> do
    emitListLen out 4
    emitUInt out 6
    emitExpr out t
    emitExpr out u
    emitExpr out typ

  Record m -> do
    emitListLen out 2
    emitUInt out 7
    emitExprMap out m

  RecordLit m -> do
    emitListLen out 2
    emitUInt out 8
    emitExprMap out m

  Field t x -> do
    emitListLen out 3
    emitUInt out 9
    emitExpr out t
    emitString out x

  ProjectByFields t xs -> do
    emitListLen out (2 + Array.length xs)
    emitUInt out 10
    emitExpr out t
    emitStringArray out xs

  ProjectByType t typ -> do
    emitListLen out 3
    emitUInt out 10
    emitExpr out t
    emitListLen out 1
    emitExpr out typ

  Union m -> do
    emitListLen out 2
    emitUInt out 11
    emitUnionMap out m

  BoolLit b ->
    emitBool out b

  BoolIf t l r -> do
    emitListLen out 4
    emitUInt out 14
    emitExpr out t
    emitExpr out l
    emitExpr out r

  NaturalLit n -> do
    emitListLen out 2
    emitUInt out 15
    emitNat out n

  IntegerLit n -> do
    emitListLen out 2
    emitUInt out 16
    emitDhallInt out n

  DoubleLit (DhallDouble d) ->
    pushBytes out (encodeDoubleBytes d)

  TextLit (Chunks pairs suffix)
    | Array.null pairs -> do
        emitListLen out 2
        emitUInt out 18
        emitString out suffix
    | otherwise -> do
        emitListLen out (2 + 2 * Array.length pairs)
        emitUInt out 18
        emitChunksPairs out pairs
        emitString out suffix

  Assert t -> do
    emitListLen out 2
    emitUInt out 19
    emitExpr out t

  Let _ _ _ _ -> do
    let ml = multiLet expr
    emitListLen out (2 + 3 * Array.length ml.bindings)
    emitUInt out 25
    emitLetBindings out ml.bindings
    emitExpr out ml.body

  Annot t typ -> do
    emitListLen out 3
    emitUInt out 26
    emitExpr out t
    emitExpr out typ

  ToMap t Nothing -> do
    emitListLen out 2
    emitUInt out 27
    emitExpr out t
  ToMap t (Just typ) -> do
    emitListLen out 3
    emitUInt out 27
    emitExpr out t
    emitExpr out typ

  With l ks r -> do
    emitListLen out 4
    emitUInt out 29
    emitExpr out l
    emitListLen out (Array.length ks)
    emitWithComponents out ks
    emitExpr out r

  ShowConstructor t -> do
    emitListLen out 2
    emitUInt out 34
    emitExpr out t

emitOp :: forall r. STArray.STArray r Int -> Int -> Expr -> Expr -> ST.ST r Unit
emitOp out opCode l r = do
  emitListLen out 4
  emitUInt out 3
  emitUInt out opCode
  emitExpr out l
  emitExpr out r

emitExprArray :: forall r. STArray.STArray r Int -> Array Expr -> ST.ST r Unit
emitExprArray out xs = go 0 (Array.length xs)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index xs i of
        Just e -> do
          emitExpr out e
          go (i + 1) len
        Nothing -> pure unit

emitStringArray :: forall r. STArray.STArray r Int -> Array String -> ST.ST r Unit
emitStringArray out xs = go 0 (Array.length xs)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index xs i of
        Just s -> do
          emitString out s
          go (i + 1) len
        Nothing -> pure unit

emitChunksPairs :: forall r. STArray.STArray r Int -> Array (Tuple String Expr) -> ST.ST r Unit
emitChunksPairs out pairs = go 0 (Array.length pairs)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index pairs i of
        Just (Tuple s e) -> do
          emitString out s
          emitExpr out e
          go (i + 1) len
        Nothing -> pure unit

emitLetBindings
  :: forall r
   . STArray.STArray r Int
  -> Array { name :: String, typ :: Maybe Expr, val :: Expr }
  -> ST.ST r Unit
emitLetBindings out bs = go 0 (Array.length bs)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index bs i of
        Just b -> do
          emitString out b.name
          case b.typ of
            Nothing -> emitNull out
            Just t -> emitExpr out t
          emitExpr out b.val
          go (i + 1) len
        Nothing -> pure unit

emitWithComponents :: forall r. STArray.STArray r Int -> Array WithComponent -> ST.ST r Unit
emitWithComponents out ks = go 0 (Array.length ks)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index ks i of
        Just WithQuestion -> do
          emitUInt out 0
          go (i + 1) len
        Just (WithLabel k) -> do
          emitString out k
          go (i + 1) len
        Nothing -> pure unit

-- Data.Map.toUnfoldable emits keys in ascending Ord String order, matching Dhall.Map.sort.
emitExprMap :: forall r. STArray.STArray r Int -> Map.Map String Expr -> ST.ST r Unit
emitExprMap out m = do
  let entries = (Map.toUnfoldable m :: Array (Tuple String Expr))
  emitMapLen out (Array.length entries)
  go 0 (Array.length entries) entries
  where
  go i len arr
    | i >= len = pure unit
    | otherwise = case Array.index arr i of
        Just (Tuple k v) -> do
          emitString out k
          emitExpr out v
          go (i + 1) len arr
        Nothing -> pure unit

emitUnionMap :: forall r. STArray.STArray r Int -> Map.Map String (Maybe Expr) -> ST.ST r Unit
emitUnionMap out m = do
  let entries = (Map.toUnfoldable m :: Array (Tuple String (Maybe Expr)))
  emitMapLen out (Array.length entries)
  go 0 (Array.length entries) entries
  where
  go i len arr
    | i >= len = pure unit
    | otherwise = case Array.index arr i of
        Just (Tuple k mv) -> do
          emitString out k
          case mv of
            Nothing -> emitNull out
            Just v -> emitExpr out v
          go (i + 1) len arr
        Nothing -> pure unit

-- | Compute the standard Dhall semantic hash (`sha256:<64 hex chars>`) of a
-- | (beta + alpha normalized) expression.
hashExpression :: Expr -> String
hashExpression expr = "sha256:" <> sha256Hex (encodeExpression expr)
