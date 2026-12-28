module Jq.Builtins
  ( evalBinOp
  , evalBinOpTag
  , evalUnaryNeg
  , evalField
  , evalIndex
  , evalSlice
  , evalBuiltin0
  , evalBuiltin0Tag
  , evalBuiltin1
  , evalBuiltin1Tag
  , evalFormat
  , valueToString
  , pathToJValue
  , jValueToPath
  , getPath
  , setPath
  , delPaths
  , indexToPathSeg
  , sliceToPathSeg
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int as Int
import Data.Int.Bits ((.|.), (.&.), shl, zshr)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.String.Common as SC
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Jq.Ast (BinOp)
import Jq.Bytecode (Builtin0(..), Builtin1, PathSeg(..), binOpToTag, builtin0ToTag, builtin1ToTag)
import Jq.Json (JValue(..), formatNumber, isNegZero, isTruthy, jqCompare, jqEq, jqRelCompare, jqRound, jqType, minNormalNumber, objDeepMerge, objDelete, objFromPairs, objHas, objKeys, objKeysSorted, objLookup, objMerge, objSet, parseJson, stringifyJson)

unsafeIdx :: forall a. Array a -> Int -> a
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Binary operators matching jq 1.7 / gojq semantics.
evalBinOp :: BinOp -> JValue -> JValue -> Either String JValue
evalBinOp op = evalBinOpTag (binOpToTag op)

evalBinOpTag :: Int -> JValue -> JValue -> Either String JValue
evalBinOpTag opTag lhs rhs = case opTag of
  0 -> Right (JBool (jqEq lhs rhs))
  1 -> Right (JBool (not (jqEq lhs rhs)))
  2 -> Right (JBool (jqRelCompare lhs rhs == LT))
  3 -> Right (JBool (jqRelCompare lhs rhs /= GT))
  4 -> Right (JBool (jqRelCompare lhs rhs == GT))
  5 -> Right (JBool (jqRelCompare lhs rhs /= LT))
  6 -> evalAdd lhs rhs
  7 -> evalSub lhs rhs
  8 -> evalMul lhs rhs
  9 -> evalDiv lhs rhs
  10 -> evalMod lhs rhs
  11 -> Right (JBool (isTruthy lhs && isTruthy rhs))
  12 -> Right (JBool (isTruthy lhs || isTruthy rhs))
  _ -> Right (if isTruthy lhs then lhs else rhs)

evalAdd :: JValue -> JValue -> Either String JValue
evalAdd lhs rhs = case lhs, rhs of
  JNull, r -> Right r
  l, JNull -> Right l
  JNum a, JNum b -> Right (JNum (a + b))
  JStr a, JStr b -> Right (JStr (a <> b))
  JArr a, JArr b -> Right (JArr (a <> b))
  JObj a, JObj b -> Right (JObj (objMerge a b))
  _, _ -> Left (typeErrBin "cannot be added" lhs rhs)

evalSub :: JValue -> JValue -> Either String JValue
evalSub lhs rhs = case lhs, rhs of
  JNum a, JNum b -> Right (JNum (a - b))
  JArr a, JArr b -> Right (JArr (Array.filter (\x -> not (Array.any (\y -> jqEq x y) b)) a))
  _, _ -> Left (typeErrBin "cannot be subtracted" lhs rhs)

evalMul :: JValue -> JValue -> Either String JValue
evalMul lhs rhs = case lhs, rhs of
  JNum a, JNum b -> Right (JNum (a * b))
  JStr s, JNum n -> repeatStr s n
  JNum n, JStr s -> repeatStr s n
  JObj a, JObj b -> Right (JObj (objDeepMerge a b))
  _, _ -> Left (typeErrBin "cannot be multiplied" lhs rhs)

repeatStr :: String -> Number -> Either String JValue
repeatStr s n
  | Number.isNaN n || n < 0.0 = Right JNull
  | not (Number.isFinite n) || n > 100000000.0 = Left "String repetition overflow"
  | otherwise =
      let
        count = Int.floor n
      in
        if count <= 0 || s == "" then Right (JStr "")
        else Right (JStr (repeatStrLoop s count))

repeatStrLoop :: String -> Int -> String
repeatStrLoop s count = tailRec go { rem: count, chunk: s, acc: "" }
  where
  go st
    | st.rem <= 0 = Done st.acc
    | otherwise =
        let
          acc' = if mod st.rem 2 == 1 then st.acc <> st.chunk else st.acc
          rem' = st.rem / 2
          chunk' = if rem' > 0 then st.chunk <> st.chunk else st.chunk
        in
          Loop { rem: rem', chunk: chunk', acc: acc' }

evalDiv :: JValue -> JValue -> Either String JValue
evalDiv lhs rhs = case lhs, rhs of
  JNum a, JNum b ->
    if b == 0.0 then Left (typeErrBin "cannot be divided because the divisor is zero" lhs rhs)
    else Right (JNum (a / b))
  JStr a, JStr b -> Right (JArr (map JStr (jqSplit b a)))
  _, _ -> Left (typeErrBin "cannot be divided" lhs rhs)

evalMod :: JValue -> JValue -> Either String JValue
evalMod lhs rhs = case lhs, rhs of
  JNum a, JNum b ->
    let
      bi = Number.trunc b
    in
      if bi == 0.0 then Left (typeErrBin "cannot be divided (remainder) because the divisor is zero" lhs rhs)
      else Right (JNum (Number.remainder (Number.trunc a) bi))
  _, _ -> Left (typeErrBin "cannot be divided (remainder)" lhs rhs)

evalUnaryNeg :: JValue -> Either String JValue
evalUnaryNeg = case _ of
  JNum n -> Right (JNum (-n))
  v -> Left (jqType v <> " (" <> stringifyJson v <> ") cannot be negated")

typeErrBin :: String -> JValue -> JValue -> String
typeErrBin msg a b =
  jqType a <> " (" <> stringifyJson a <> ") and " <> jqType b <> " (" <> stringifyJson b <> ") " <> msg

-- | Field access, indexing, slicing.
evalField :: String -> JValue -> Either String JValue
evalField k = case _ of
  JNull -> Right JNull
  JObj pairs -> Right (fromMaybe JNull (objLookup k pairs))
  v -> Left ("Cannot index " <> jqType v <> " with string \"" <> k <> "\"")

evalIndex :: JValue -> JValue -> Either String JValue
evalIndex idx target = case target, idx of
  JNull, JStr _ -> Right JNull
  JNull, JNum _ -> Right JNull
  JObj pairs, JStr k -> Right (fromMaybe JNull (objLookup k pairs))
  JArr arr, JNum n ->
    if Number.isNaN n || not (Number.isFinite n) then Right JNull
    else
      let
        t = Number.trunc n
        len = Array.length arr
        lenN = Int.toNumber len
      in
        if t >= lenN || t < -lenN then Right JNull
        else
          let
            raw = Int.floor t
            i = if raw < 0 then len + raw else raw
          in
            Right (fromMaybe JNull (Array.index arr i))
  JArr arr, JArr sub -> Right (JArr (map (\i -> JNum (Int.toNumber i)) (findSubarrayIndices sub arr)))
  _, _ -> Left ("Cannot index " <> jqType target <> " with " <> jqType idx)

indexToPathSeg :: JValue -> JValue -> Either String PathSeg
indexToPathSeg idx _ = case idx of
  JStr k -> Right (PathKey k)
  JNum n -> Right (PathIdx n)
  _ -> Left ("Invalid path index of type " <> jqType idx)

normalizeSlice :: Int -> Maybe Number -> Maybe Number -> Either String (Tuple Int Int)
normalizeSlice len mStart mEnd =
  let
    s = case mStart of
      Nothing -> 0
      Just n -> clampSliceBound len false n
    e = case mEnd of
      Nothing -> len
      Just n -> clampSliceBound len true n
  in
    Right (Tuple s (if e < s then s else e))

clampSliceBound :: Int -> Boolean -> Number -> Int
clampSliceBound len isEnd n
  | Number.isNaN n = if isEnd then len else 0
  | not (Number.isFinite n) = if n > 0.0 then len else 0
  | otherwise =
      let
        lenN = Int.toNumber len
        adj = if n < 0.0 then n + lenN else n
      in
        if adj <= 0.0 then 0
        else if adj >= lenN then len
        else if isEnd then Int.ceil adj
        else Int.floor adj

evalSlice :: Maybe JValue -> Maybe JValue -> JValue -> Either String JValue
evalSlice mStart mEnd target = do
  startNum <- extractSliceBound mStart
  endNum <- extractSliceBound mEnd
  case target of
    JNull -> Right JNull
    JArr arr -> do
      Tuple s e <- normalizeSlice (Array.length arr) startNum endNum
      Right (JArr (Array.slice s e arr))
    JStr str -> do
      let cps = CP.toCodePointArray str
      Tuple s e <- normalizeSlice (Array.length cps) startNum endNum
      Right (JStr (CP.fromCodePointArray (Array.slice s e cps)))
    _ -> Left ("Cannot slice " <> jqType target)

sliceToPathSeg :: Maybe JValue -> Maybe JValue -> JValue -> Either String PathSeg
sliceToPathSeg mStart mEnd _ = do
  startNum <- extractSliceBound mStart
  endNum <- extractSliceBound mEnd
  Right (PathSlice startNum endNum)

extractSliceBound :: Maybe JValue -> Either String (Maybe Number)
extractSliceBound = case _ of
  Nothing -> Right Nothing
  Just JNull -> Right Nothing
  Just (JNum n) -> Right (Just n)
  Just v -> Left ("Start and end indices of a slice must be numbers, not " <> jqType v)

-- | Path conversion & path operations (`getpath`, `setpath`, `delpaths`).
pathToJValue :: Array PathSeg -> JValue
pathToJValue segs = JArr (map segToJ segs)
  where
  segToJ = case _ of
    PathKey k -> JStr k
    PathIdx n -> JNum n
    PathSlice ms me ->
      JObj
        [ Tuple "start" (case ms of
            Just s -> JNum s
            Nothing -> JNull)
        , Tuple "end" (case me of
            Just e -> JNum e
            Nothing -> JNull)
        ]

jValueToPath :: JValue -> Either String (Array PathSeg)
jValueToPath = case _ of
  JArr items -> traverseEither parseSeg items
  v -> Left ("Path must be specified as an array, not " <> jqType v)
  where
  parseSeg = case _ of
    JStr k -> Right (PathKey k)
    JNum n -> Right (PathIdx n)
    JObj pairs -> do
      ms <- parseSliceKey "start" pairs
      me <- parseSliceKey "end" pairs
      Right (PathSlice ms me)
    v -> Left ("Invalid path segment of type " <> jqType v)
  parseSliceKey k pairs = case objLookup k pairs of
    Nothing -> Left "Array/string slice indices must be integers"
    Just JNull -> Right Nothing
    Just (JNum n) -> Right (Just n)
    Just _ -> Left "Array/string slice indices must be integers"

getPath :: Array PathSeg -> JValue -> Either String JValue
getPath segs root = go 0 root
  where
  len = Array.length segs
  go i cur
    | i >= len = Right cur
    | otherwise = case stepSeg (unsafeIdx segs i) cur of
        Left err -> Left err
        Right next -> go (i + 1) next
  stepSeg seg cur = case seg of
    PathKey k -> evalField k cur
    PathIdx n -> evalIndex (JNum n) cur
    PathSlice ms me -> evalSlice (map JNum ms) (map JNum me) cur

setPath :: Array PathSeg -> JValue -> JValue -> Either String JValue
setPath segs newVal root = go 0 root
  where
  len = Array.length segs
  go i cur
    | i >= len = Right newVal
    | otherwise = case unsafeIdx segs i of
        PathKey k -> case cur of
          JNull -> do
            child <- go (i + 1) JNull
            Right (JObj [ Tuple k child ])
          JObj pairs -> do
            let existing = fromMaybe JNull (objLookup k pairs)
            child <- go (i + 1) existing
            Right (JObj (objSet k child pairs))
          _ -> Left ("Cannot index " <> jqType cur <> " with string \"" <> k <> "\"")
        PathIdx rawNum ->
          if Number.isNaN rawNum || not (Number.isFinite rawNum) then
            Left "Out of bounds array index"
          else
            let
              t = Number.trunc rawNum
            in
              case cur of
                JNull ->
                  if t < 0.0 then Left "Out of bounds negative array index"
                  else if t > 10000000.0 then Left "Array index too large"
                  else do
                    let idx = Int.floor t
                    child <- go (i + 1) JNull
                    Right (JArr (setArrPad [] idx child))
                JArr arr ->
                  let
                    alen = Array.length arr
                    adj = if t < 0.0 then Int.toNumber alen + t else t
                  in
                    if adj < 0.0 then Left "Out of bounds negative array index"
                    else if adj > 10000000.0 then Left "Array index too large"
                    else do
                      let idx = Int.floor adj
                      let existing = if idx < alen then unsafeIdx arr idx else JNull
                      child <- go (i + 1) existing
                      Right (JArr (setArrPad arr idx child))
                _ -> Left ("Cannot index " <> jqType cur <> " with number")
        PathSlice ms me -> case cur of
          JNull ->
            if i + 1 == len then
              case newVal of
                JArr repl -> Right (JArr repl)
                _ -> Left "A slice of an array can only be assigned another array"
            else
              go (i + 1) (JArr [])
          JArr arr -> do
            let alen = Array.length arr
            Tuple s e <- normalizeSlice alen ms me
            if i + 1 == len then
              case newVal of
                JArr repl -> Right (JArr (Array.slice 0 s arr <> repl <> Array.slice e alen arr))
                _ -> Left "A slice of an array can only be assigned another array"
            else do
              let sub = Array.slice s e arr
              updatedSub <- go (i + 1) (JArr sub)
              case updatedSub of
                JArr repl -> Right (JArr (Array.slice 0 s arr <> repl <> Array.slice e alen arr))
                _ -> Left "A slice of an array can only be assigned another array"
          _ -> Left ("Cannot slice " <> jqType cur)

setArrPad :: Array JValue -> Int -> JValue -> Array JValue
setArrPad arr idx val =
  let
    len = Array.length arr
  in
    if idx < len then fromMaybe arr (Array.updateAt idx val arr)
    else
      let
        padCount = idx - len
        padding = Array.replicate padCount JNull
      in
        arr <> padding <> [ val ]

-- | Simultaneous deletion of multiple paths with zero index-shifting bugs.
delPaths :: Array (Array PathSeg) -> JValue -> Either String JValue
delPaths paths val
  | Array.null paths = Right val
  | Array.any Array.null paths = Right JNull
  | otherwise = case val of
      JNull -> Right JNull
      JObj pairs -> delPathsObj paths pairs
      JArr arr -> delPathsArr paths arr
      _ -> Left ("Cannot delete paths from " <> jqType val)

delPathsObj :: Array (Array PathSeg) -> Array (Tuple String JValue) -> Either String JValue
delPathsObj paths pairs = do
  -- Validate all heads are string keys
  validated <- traverseEither splitHead paths
  let
    -- Collect keys deleted directly (tail is empty) vs keys with nested sub-deletions
    step acc (Tuple k rest) =
      if Array.null rest then
        objDelete k acc
      else case objLookup k acc of
        Nothing -> acc
        Just _ -> acc
    directDeleted = Array.foldl step pairs validated
    -- Group remaining nested deletions by key
    nestedKeys = Array.nub (Array.mapMaybe (\(Tuple k rest) -> if Array.null rest then Nothing else Just k) validated)
  result <- foldEither (applyNestedObj validated) directDeleted nestedKeys
  Right (JObj result)
  where
  splitHead p = case Array.uncons p of
    Just { head: PathKey k, tail } -> Right (Tuple k tail)
    Just { head: PathIdx _, tail: _ } -> Left "Cannot delete number field of object"
    Just { head: PathSlice _ _, tail: _ } -> Left "Cannot delete slice of object"
    Nothing -> Right (Tuple "" [])
  applyNestedObj validated acc k =
    case objLookup k acc of
      Nothing -> Right acc
      Just child ->
        let
          subPaths = Array.mapMaybe (\(Tuple k2 rest) -> if k2 == k && not (Array.null rest) then Just rest else Nothing) validated
        in
          case delPaths subPaths child of
            Left err -> Left err
            Right child' -> Right (objSet k child' acc)

delPathsArr :: Array (Array PathSeg) -> Array JValue -> Either String JValue
delPathsArr paths arr = do
  let len = Array.length arr
  expanded <- expandArrHeads len paths
  -- Group deletions/nested sub-paths by array index in O(M log M) instead of O(N * M).
  let
    insertEntry m (Tuple idx tail) =
      if Array.null tail then
        Map.insert idx Nothing m
      else case Map.lookup idx m of
        Just Nothing -> m -- whole element already marked for deletion
        Just (Just existing) -> Map.insert idx (Just (Cons tail existing)) m
        Nothing -> Map.insert idx (Just (Cons tail Nil)) m
    grouped = Array.foldl insertEntry Map.empty expanded
  res <- buildFilteredArr 0 len arr grouped Nil
  Right (JArr (Array.fromFoldable (List.reverse res)))
  where
  expandArrHeads len ps = foldEither (expandOne len) [] ps
  expandOne len acc p = case Array.uncons p of
    Nothing -> Right acc
    Just { head: PathIdx rawNum, tail } ->
      if Number.isNaN rawNum || not (Number.isFinite rawNum) then Right acc
      else
        let
          t = Number.trunc rawNum
          lenN = Int.toNumber len
          adj = if rawNum < 0.0 then lenN + t else t
        in
          if adj < 0.0 || adj >= lenN then Right acc
          else Right (Array.snoc acc (Tuple (Int.floor adj) tail))
    Just { head: PathSlice ms me, tail } -> do
      Tuple s e <- normalizeSlice len ms me
      expandSliceDel s e tail acc
    Just { head: PathKey _, tail: _ } -> Left "Cannot delete string key from array"
  expandSliceDel s e tail acc =
    case Array.uncons tail of
      Nothing -> Right (acc <> map (\i -> Tuple i []) (rangeInts s e))
      Just { head: PathIdx rawNum, tail: tail2 } ->
        if Number.isNaN rawNum || not (Number.isFinite rawNum) then Right acc
        else
          let
            sliceLen = e - s
            t = Number.trunc rawNum
            sliceLenN = Int.toNumber sliceLen
            adj = if rawNum < 0.0 then sliceLenN + t else t
          in
            if adj < 0.0 || adj >= sliceLenN then Right acc
            else Right (Array.snoc acc (Tuple (s + Int.floor adj) tail2))
      Just { head: PathSlice ms2 me2, tail: tail2 } -> do
        Tuple s2 e2 <- normalizeSlice (e - s) ms2 me2
        expandSliceDel (s + s2) (s + e2) tail2 acc
      Just { head: PathKey _, tail: _ } -> Left "Cannot delete string key from array"
  buildFilteredArr i len elems grouped acc
    | i >= len = Right acc
    | otherwise =
        let elem = unsafeIdx elems i
        in case Map.lookup i grouped of
          Nothing -> buildFilteredArr (i + 1) len elems grouped (Cons elem acc)
          Just Nothing -> buildFilteredArr (i + 1) len elems grouped acc
          Just (Just revSubs) -> do
            elem' <- delPaths (Array.fromFoldable (List.reverse revSubs)) elem
            buildFilteredArr (i + 1) len elems grouped (Cons elem' acc)

rangeInts :: Int -> Int -> Array Int
rangeInts s e
  | s >= e = []
  | otherwise = ST.run do
      out <- STArray.new
      ST.for s e \i -> STArray.push i out
      STArray.unsafeFreeze out

-- | Fast unboxed numeric sum loop for `add` on arrays of numbers/nulls; falls back cleanly to
-- | `foldEither evalAdd` if any non-number/non-null element is encountered.
addArrFast :: Array JValue -> Either String JValue
addArrFast arr =
  let len = Array.length arr
  in if len == 0 then Right JNull
     else findFirst 0 len
  where
  findFirst i len
    | i >= len = Right JNull
    | otherwise = case unsafeIdx arr i of
        JNull -> findFirst (i + 1) len
        JNum x -> sumNums (i + 1) len x
        first -> foldFrom (i + 1) len first
  sumNums i len acc
    | i >= len = Right (JNum acc)
    | otherwise = case unsafeIdx arr i of
        JNum x -> sumNums (i + 1) len (acc + x)
        JNull -> sumNums (i + 1) len acc
        other -> case evalAdd (JNum acc) other of
          Left err -> Left err
          Right next -> foldFrom (i + 1) len next
  foldFrom i len acc
    | i >= len = Right acc
    | otherwise = case evalAdd acc (unsafeIdx arr i) of
        Left err -> Left err
        Right next -> foldFrom (i + 1) len next

-- | Zero-argument built-in function evaluator (no temporary args array allocation).
evalBuiltin0 :: Builtin0 -> JValue -> Either String JValue
evalBuiltin0 bid input = case bid of
  B0Format fmt -> evalFormat fmt input
  _ -> evalBuiltin0Tag (builtin0ToTag bid) input

evalBuiltin0Tag :: Int -> JValue -> Either String JValue
evalBuiltin0Tag tag input = case tag of
  0 -> case input of
    JObj pairs -> Right (JArr (map JStr (objKeysSorted pairs)))
    JArr arr -> Right (JArr (map (\i -> JNum (Int.toNumber i)) (rangeInts 0 (Array.length arr))))
    _ -> Left (jqType input <> " has no keys")

  1 -> case input of
    JObj pairs -> Right (JArr (map JStr (objKeys pairs)))
    JArr arr -> Right (JArr (map (\i -> JNum (Int.toNumber i)) (rangeInts 0 (Array.length arr))))
    _ -> Left (jqType input <> " has no keys")

  2 -> case input of
    JNull -> Right (JNum 0.0)
    JNum n -> Right (JNum (Number.abs n))
    JStr s -> Right (JNum (Int.toNumber (CP.length s)))
    JArr arr -> Right (JNum (Int.toNumber (Array.length arr)))
    JObj pairs -> Right (JNum (Int.toNumber (Array.length pairs)))
    JBool _ -> Left "boolean has no length"

  3 -> case input of
    JStr s -> Right (JNum (Int.toNumber (utf8Length s)))
    _ -> Left (jqType input <> " only strings have UTF-8 byte length")

  4 -> Right (JStr (jqType input))

  5 -> case input of
    JArr arr -> addArrFast arr
    JObj pairs ->
      if Array.null pairs then Right JNull
      else foldEither (\acc (Tuple _ v) -> evalAdd acc v) JNull pairs
    _ -> Left ("Cannot iterate over " <> jqType input)

  6 -> case input of
    JArr arr -> Right (JArr (flattenAll arr))
    _ -> Left ("Cannot flatten " <> jqType input)

  7 -> case input of
    JArr arr -> Right (JArr (Array.reverse arr))
    _ -> Left ("Cannot index " <> jqType input <> " with number")

  8 -> case input of
    JArr arr -> Right (JArr (Array.sortBy jqCompare arr))
    _ -> Left (jqType input <> " cannot be sorted, as it is not an array")

  9 -> case input of
    JArr arr ->
      let
        sorted = Array.sortBy jqCompare arr
      in
        Right (JArr (dedupSorted sorted))
    _ -> Left (jqType input <> " cannot be sorted, as it is not an array")

  10 -> case input of
    JArr arr -> case Array.uncons arr of
      Nothing -> Right JNull
      Just { head, tail } -> Right (Array.foldl (\best x -> if jqCompare x best == LT then x else best) head tail)
    _ -> Left (jqType input <> " is not an array")

  11 -> case input of
    JArr arr -> case Array.uncons arr of
      Nothing -> Right JNull
      Just { head, tail } -> Right (Array.foldl (\best x -> if jqCompare x best /= LT then x else best) head tail)
    _ -> Left (jqType input <> " is not an array")

  12 -> case input of
    JObj pairs ->
      Right (JArr (map (\(Tuple k v) -> JObj [ Tuple "key" (JStr k), Tuple "value" v ]) pairs))
    JArr arr ->
      Right (JArr (Array.mapWithIndex (\i v -> JObj [ Tuple "key" (JNum (Int.toNumber i)), Tuple "value" v ]) arr))
    _ -> Left (jqType input <> " has no keys")

  13 -> case input of
    JArr items -> do
      pairs <- traverseEither parseEntry items
      Right (JObj (objFromPairs pairs))
    _ -> Left ("Cannot iterate over " <> jqType input)

  14 -> case input of
    JStr s -> Right (JStr (asciiTransform 65 90 32 s))
    _ -> Left ("ascii_downcase requires string input, not " <> jqType input)

  15 -> case input of
    JStr s -> Right (JStr (asciiTransform 97 122 (-32) s))
    _ -> Left ("ascii_upcase requires string input, not " <> jqType input)

  16 -> case input of
    JNum n -> Right (JNum n)
    JStr s -> case parseJqNumberString s of
      Just n -> Right (JNum n)
      Nothing -> Left ("string (\"" <> s <> "\") cannot be parsed as a number")
    _ -> Left (jqType input <> " cannot be parsed as a number")

  17 -> Right (JStr (valueToString input))

  18 -> case input of
    JBool b -> Right (JBool b)
    JStr "true" -> Right (JBool true)
    JStr "false" -> Right (JBool false)
    _ -> Left (jqType input <> " cannot be parsed as a boolean")

  19 -> case input of
    JStr s -> parseJson s
    _ -> Left (jqType input <> " only strings can be parsed")

  20 -> Right (JStr (stringifyJson input))

  21 -> case input of
    JNum n -> Right (JNum (Number.floor n))
    _ -> Left ("floor requires a number, not " <> jqType input)

  22 -> case input of
    JNum n -> Right (JNum (Number.ceil n))
    _ -> Left ("ceil requires a number, not " <> jqType input)

  23 -> case input of
    JNum n -> Right (JNum (jqRound n))
    _ -> Left ("round requires a number, not " <> jqType input)

  24 -> case input of
    JNum n -> Right (JNum (Number.trunc n))
    _ -> Left ("trunc requires a number, not " <> jqType input)

  25 -> case input of
    JNum n -> Right (JNum (Number.abs n))
    _ -> Right input

  26 -> case input of
    JNum n -> Right (JNum (Number.abs n))
    _ -> Left (jqType input <> " (" <> stringifyJson input <> ") number required")

  27 -> case input of
    JNum n -> Right (JNum (Number.sqrt n))
    _ -> Left ("sqrt requires a number, not " <> jqType input)

  28 -> Right (JBool (not (isTruthy input)))

  29 -> case input of
    JStr s -> Right (JArr (map (\cp -> JNum (Int.toNumber (fromEnum cp))) (CP.toCodePointArray s)))
    _ -> Left "explode input must be a string"

  30 -> case input of
    JArr arr -> do
      cps <- traverseEither toCp arr
      Right (JStr (CP.fromCodePointArray cps))
    _ -> Left "implode input must be an array"

  31 -> case input of
    JArr rows -> do
      mat <- traverseEither expectArrOrNull rows
      let maxCols = Array.foldl (\m r -> max m (Array.length r)) 0 mat
      Right (JArr (map (\c -> JArr (map (\r -> fromMaybe JNull (Array.index r c)) mat)) (rangeInts 0 maxCols)))
    _ -> Left "transpose input must be an array"

  32 -> Right (JNum Number.infinity)
  33 -> Right (JNum Number.nan)
  34 -> case input of
    JNum n -> Right (JBool (not (Number.isFinite n) && not (Number.isNaN n)))
    _ -> Right (JBool false)
  35 -> case input of
    JNum n -> Right (JBool (Number.isNaN n))
    _ -> Right (JBool false)
  36 -> case input of
    JNum n -> Right (JBool (Number.isFinite n))
    _ -> Right (JBool false)
  37 -> case input of
    JNum n -> Right (JBool (Number.isFinite n && Number.abs n >= minNormalNumber))
    _ -> Right (JBool false)

  -- Helper builtins receiving JArr of [keysArr, idxNum, origVal]
  38 -> case input of
    JArr pairs ->
      let
        sorted = Array.sortBy compareKeyedPair pairs
      in
        Right (JArr (map extractPairVal sorted))
    _ -> Left "sort_by requires an array"

  39 -> case input of
    JArr pairs ->
      let
        sorted = Array.sortBy compareKeyedPair pairs
      in
        Right (JArr (groupSortedPairs sorted))
    _ -> Left "group_by requires an array"

  40 -> case input of
    JArr pairs ->
      let
        sorted = Array.sortBy compareKeyedPair pairs
      in
        Right (JArr (uniqueSortedPairs sorted))
    _ -> Left "unique_by requires an array"

  41 -> case input of
    JArr pairs -> case Array.uncons pairs of
      Nothing -> Right JNull
      Just { head, tail } ->
        Right (extractPairVal (Array.foldl (\best x -> if jqCompare (extractPairKey x) (extractPairKey best) == LT then x else best) head tail))
    _ -> Left "min_by requires an array"

  42 -> case input of
    JArr pairs -> case Array.uncons pairs of
      Nothing -> Right JNull
      Just { head, tail } ->
        Right (extractPairVal (Array.foldl (\best x -> if jqCompare (extractPairKey x) (extractPairKey best) /= LT then x else best) head tail))
    _ -> Left "max_by requires an array"

  _ -> Left "Internal error: unknown builtin0 tag"

-- | One-argument built-in function evaluator (direct arg0 and input, zero array/Maybe overhead).
evalBuiltin1 :: Builtin1 -> JValue -> JValue -> Either String JValue
evalBuiltin1 bid = evalBuiltin1Tag (builtin1ToTag bid)

evalBuiltin1Tag :: Int -> JValue -> JValue -> Either String JValue
evalBuiltin1Tag tag arg0 input = case tag of
  0 -> case input, arg0 of
    JNull, _ -> Right (JBool false)
    JObj pairs, JStr k -> Right (JBool (objHas k pairs))
    JArr arr, JNum n ->
      if Number.isNaN n || not (Number.isFinite n) then Right (JBool false)
      else
        let
          t = Number.trunc n
          lenN = Int.toNumber (Array.length arr)
        in
          Right (JBool (t >= 0.0 && t < lenN))
    _, _ -> Left ("Cannot check whether " <> jqType input <> " has a " <> jqType arg0 <> " key")

  1 -> case input, arg0 of
    JArr arr, JNum d ->
      if Number.isNaN d || d < 0.0 then Left "flatten depth must not be negative"
      else if not (Number.isFinite d) || d > 1000000.0 then Right (JArr (flattenAll arr))
      else Right (JArr (flattenDepth (Int.ceil d) arr))
    _, _ -> Left "flatten/1 requires an array input and numeric depth"

  2 -> case arg0 of
    JArr rawPaths ->
      case input of
        JNull -> do
          _ <- traverseEither checkArrPath rawPaths
          Right JNull
        _ -> do
          segsList <- traverseEither jValueToPath rawPaths
          delPaths segsList input
    v -> Left ("Paths must be specified as an array, not " <> jqType v)

  3 -> case input, arg0 of
    JStr s, JStr sep -> Right (JArr (map JStr (jqSplit sep s)))
    _, _ -> Left "split input and separator must be strings"

  4 -> case input, arg0 of
    JArr arr, JStr sep -> joinArrFast sep arr
    JObj pairs, JStr sep -> do
      parts <- traverseEither (\(Tuple _ v) -> joinElem v) pairs
      Right (JStr (SC.joinWith sep parts))
    _, _ -> Left ("Cannot join " <> jqType input)

  5 -> case input, arg0 of
    JStr s, JStr pfx -> Right (JBool (CU.take (CU.length pfx) s == pfx))
    _, _ -> Left "startswith() requires string inputs"

  6 -> case input, arg0 of
    JStr s, JStr sfx ->
      let
        ls = CU.length s
        lp = CU.length sfx
      in
        Right (JBool (lp <= ls && CU.drop (ls - lp) s == sfx))
    _, _ -> Left "endswith() requires string inputs"

  7 -> case input, arg0 of
    JStr s, JStr pfx ->
      let
        lp = CU.length pfx
      in
        Right (JStr (if CU.take lp s == pfx then CU.drop lp s else s))
    v, _ -> Right v

  8 -> case input, arg0 of
    JStr s, JStr sfx ->
      let
        ls = CU.length s
        lp = CU.length sfx
      in
        Right (JStr (if lp <= ls && CU.drop (ls - lp) s == sfx then CU.take (ls - lp) s else s))
    v, _ -> Right v

  9 -> jqContains input arg0

  10 -> jqContains arg0 input

  11 -> evalIndices arg0 input

  12 -> case evalIndices arg0 input of
    Left err -> Left err
    Right JNull -> Right JNull
    Right (JArr arr) -> Right (fromMaybe JNull (Array.index arr 0))
    Right v -> Left ("Cannot index " <> jqType v <> " with number")

  13 -> case evalIndices arg0 input of
    Left err -> Left err
    Right JNull -> Right JNull
    Right (JArr arr) -> Right (fromMaybe JNull (Array.last arr))
    Right v -> Left ("Cannot index " <> jqType v <> " with number")

  14 -> case input of
    JArr arr -> Right (JNum (Int.toNumber (bsearchLoop arr arg0)))
    _ -> Left "bsearch input must be an array"

  _ -> Left "Internal error: unknown builtin1 tag"

-- | Keyed pair helpers: each pair is `JArr [keys, idx, elem]`.
extractPairKey :: JValue -> JValue
extractPairKey (JArr arr) = fromMaybe JNull (Array.index arr 0)
extractPairKey _ = JNull

extractPairIdx :: JValue -> JValue
extractPairIdx (JArr arr) = fromMaybe JNull (Array.index arr 1)
extractPairIdx _ = JNull

extractPairVal :: JValue -> JValue
extractPairVal (JArr arr) = fromMaybe JNull (Array.index arr 2)
extractPairVal _ = JNull

compareKeyedPair :: JValue -> JValue -> Ordering
compareKeyedPair a b = case jqCompare (extractPairKey a) (extractPairKey b) of
  EQ -> jqCompare (extractPairIdx a) (extractPairIdx b)
  ord -> ord

groupSortedPairs :: Array JValue -> Array JValue
groupSortedPairs sorted =
  case Array.uncons sorted of
    Nothing -> []
    Just { head, tail } ->
      let
        step st item =
          let
            k = extractPairKey item
            v = extractPairVal item
          in
            if jqEq k st.curKey then
              st { curGroup = Cons v st.curGroup }
            else
              { curKey: k
              , curGroup: Cons v Nil
              , done: Cons (JArr (Array.fromFoldable (List.reverse st.curGroup))) st.done
              }
        finalSt = Array.foldl step { curKey: extractPairKey head, curGroup: Cons (extractPairVal head) Nil, done: Nil } tail
        allGroups = Cons (JArr (Array.fromFoldable (List.reverse finalSt.curGroup))) finalSt.done
      in
        Array.fromFoldable (List.reverse allGroups)

uniqueSortedPairs :: Array JValue -> Array JValue
uniqueSortedPairs sorted =
  case Array.uncons sorted of
    Nothing -> []
    Just { head, tail } ->
      let
        step st item =
          let
            k = extractPairKey item
          in
            if jqEq k st.lastKey then st
            else { lastKey: k, acc: Cons (extractPairVal item) st.acc }
        finalSt = Array.foldl step { lastKey: extractPairKey head, acc: Cons (extractPairVal head) Nil } tail
      in
        Array.fromFoldable (List.reverse finalSt.acc)

dedupSorted :: Array JValue -> Array JValue
dedupSorted sorted =
  case Array.uncons sorted of
    Nothing -> []
    Just { head, tail } ->
      let
        step st x =
          if jqEq x st.last then st
          else { last: x, acc: Cons x st.acc }
        finalSt = Array.foldl step { last: head, acc: Cons head Nil } tail
      in
        Array.fromFoldable (List.reverse finalSt.acc)

flattenAll :: Array JValue -> Array JValue
flattenAll arr = Array.concatMap step arr
  where
  step = case _ of
    JArr sub -> flattenAll sub
    v -> [ v ]

flattenDepth :: Int -> Array JValue -> Array JValue
flattenDepth d arr
  | d <= 0 = arr
  | otherwise = Array.concatMap step arr
      where
      step = case _ of
        JArr sub -> flattenDepth (d - 1) sub
        v -> [ v ]

parseEntry :: JValue -> Either String (Tuple String JValue)
parseEntry = case _ of
  JObj pairs ->
    let
      lookupTruthy k = case objLookup k pairs of
        Just v | isTruthy v -> Just v
        _ -> Nothing
      mKey = case lookupTruthy "key" of
        Just k -> Just k
        Nothing -> case lookupTruthy "Key" of
          Just k -> Just k
          Nothing -> case lookupTruthy "name" of
            Just k -> Just k
            Nothing -> objLookup "Name" pairs
      val = case objLookup "value" pairs of
        Just v -> v
        Nothing -> fromMaybe JNull (objLookup "Value" pairs)
    in
      case mKey of
        Just (JStr k) -> Right (Tuple k val)
        Just other -> Left ("Cannot use " <> jqType other <> " (" <> stringifyJson other <> ") as object key")
        Nothing -> Left "Cannot use null (null) as object key"
  v -> Left ("Cannot index " <> jqType v <> " with string \"key\"")

joinElem :: JValue -> Either String String
joinElem = case _ of
  JNull -> Right ""
  JStr s -> Right s
  JNum n -> Right (formatNumber n)
  JBool true -> Right "true"
  JBool false -> Right "false"
  v -> Left ("string and " <> jqType v <> " cannot be added")

valueToString :: JValue -> String
valueToString = case _ of
  JStr s -> s
  v -> stringifyJson v

jqSplit :: String -> String -> Array String
jqSplit sep s
  | sep == "" = map CP.singleton (CP.toCodePointArray s)
  | s == "" = []
  | otherwise = SC.split (Pattern sep) s

joinArrFast :: String -> Array JValue -> Either String JValue
joinArrFast sep arr =
  let len = Array.length arr
  in if len == 0 then Right (JStr "")
     else ST.run do
       out <- STArray.new
       idxRef <- STRef.new 0
       errRef <- STRef.new (Nothing :: Maybe String)
       ST.while
         ( do
             i <- STRef.read idxRef
             e <- STRef.read errRef
             pure (i < len && e == Nothing)
         )
         ( do
             i <- STRef.read idxRef
             case joinElem (unsafeIdx arr i) of
               Left err -> STRef.write (Just err) errRef
               Right s -> do
                 _ <- STArray.push s out
                 _ <- STRef.write (i + 1) idxRef
                 pure (Nothing :: Maybe String)
         )
       mErr <- STRef.read errRef
       case mErr of
         Just err -> pure (Left err)
         Nothing -> do
           parts <- STArray.unsafeFreeze out
           pure (Right (JStr (SC.joinWith sep parts)))

-- | Fast O(N) ASCII case transform.
-- | Scans ASCII strings directly without allocating `Array Char`, switching to
-- | `CP.toCodePointArray` immediately on the first non-ASCII code unit (>= 0x80).
asciiTransform :: Int -> Int -> Int -> String -> String
asciiTransform lo hi delta s =
  let len = CU.length s
  in case scanAsciiTransform lo hi s 0 len of
       0 -> s
       1 ->
         let fb = cpOf 63
         in CP.fromCodePointArray $ ST.run do
              out <- STArray.new
              ST.for 0 len \i ->
                let
                  c = case CU.charAt i s of
                    Just ch -> toCharCode ch
                    Nothing -> 63
                  c2 = if c >= lo && c <= hi then c + delta else c
                in
                  STArray.push (fromMaybe fb (toEnum c2)) out
              STArray.unsafeFreeze out
       _ ->
         let
           cps = CP.toCodePointArray s
           clen = Array.length cps
         in
           if not (needsTransformCps lo hi cps 0 clen) then s
           else CP.fromCodePointArray $ ST.run do
             out <- STArray.new
             ST.for 0 clen \i ->
               let
                 cp = unsafeIdx cps i
                 c = fromEnum cp
               in
                 if c >= lo && c <= hi then
                   STArray.push (fromMaybe cp (toEnum (c + delta))) out
                 else
                   STArray.push cp out
             STArray.unsafeFreeze out

-- | Returns 0 = pure ASCII & no transform needed, 1 = pure ASCII & transform needed, 2 = non-ASCII encountered.
scanAsciiTransform :: Int -> Int -> String -> Int -> Int -> Int
scanAsciiTransform lo hi s i len = go i 0
  where
  go idx changed
    | idx >= len = changed
    | otherwise = case CU.charAt idx s of
        Nothing -> 2
        Just ch ->
          let c = toCharCode ch
          in if c >= 0x80 then 2
             else if c >= lo && c <= hi then go (idx + 1) 1
             else go (idx + 1) changed

needsTransformCps :: Int -> Int -> Array CodePoint -> Int -> Int -> Boolean
needsTransformCps lo hi cps i len
  | i >= len = false
  | otherwise =
      let c = fromEnum (unsafeIdx cps i)
      in if c >= lo && c <= hi then true
         else needsTransformCps lo hi cps (i + 1) len

cpOf :: Int -> CodePoint
cpOf n = fromMaybe (CP.codePointFromChar ' ') (toEnum n)

toCp :: JValue -> Either String CodePoint
toCp = case _ of
  JNum n
    | Number.isNaN n -> Left "number (null) can't be imploded, unicode codepoint needs to be numeric"
    | not (Number.isFinite n) -> Right (cpOf 65533)
    | otherwise ->
        let
          t = Number.trunc n
        in
          if t < 0.0 || t > 1114111.0 then Right (cpOf 65533)
          else
            let
              code = Int.floor t
            in
              if code >= 55296 && code <= 57343 then Right (cpOf 65533)
              else Right (cpOf code)
  v -> Left ("implode elements must be numbers, not " <> jqType v)

-- | Parses jq `tonumber` strings, supporting optional whitespace, leading `+`/`-`,
-- | leading dot (`.5`), trailing dot (`1.`), leading zeros (`01`), and scientific notation.
parseJqNumberString :: String -> Maybe Number
parseJqNumberString s =
  let
    cps = CP.toCodePointArray s
    len = Array.length cps
    i0 = skipWsCps cps len 0
    end0 = trimWsEndCps cps len
  in
    if i0 >= end0 then Nothing
    else
      let
        c0 = cpCodeAt cps i0
        isNeg = c0 == 45
        iSign = if c0 == 43 || c0 == 45 then i0 + 1 else i0
        iIntEnd = scanDigitsCps cps end0 iSign
        intCount = iIntEnd - iSign
        hasDot = iIntEnd < end0 && cpCodeAt cps iIntEnd == 46
        iFracStart = if hasDot then iIntEnd + 1 else iIntEnd
        iFracEnd = if hasDot then scanDigitsCps cps end0 iFracStart else iIntEnd
        fracCount = iFracEnd - iFracStart
      in
        if intCount + fracCount == 0 then Nothing
        else
          let
            cExp = if iFracEnd < end0 then cpCodeAt cps iFracEnd else -1
            hasExp = cExp == 101 || cExp == 69
            expRes =
              if hasExp then
                let
                  e1 = iFracEnd + 1
                  cES = if e1 < end0 then cpCodeAt cps e1 else -1
                  e2 = if cES == 43 || cES == 45 then e1 + 1 else e1
                  eEnd = scanDigitsCps cps end0 e2
                in
                  if eEnd == e2 then Nothing else Just eEnd
              else Just iFracEnd
          in
            case expRes of
              Nothing -> Nothing
              Just iFinal ->
                if iFinal /= end0 then Nothing
                else
                  let
                    intRaw = CP.fromCodePointArray (Array.slice iSign iIntEnd cps)
                    intNorm = if intCount == 0 then "0" else stripLeadingZeros intRaw
                    fracPart =
                      if hasDot then
                        if fracCount == 0 then ".0"
                        else "." <> CP.fromCodePointArray (Array.slice iFracStart iFracEnd cps)
                      else ""
                    expPart = CP.fromCodePointArray (Array.slice iFracEnd iFinal cps)
                    normStr = (if isNeg then "-" else "") <> intNorm <> fracPart <> expPart
                  in
                    case Number.fromString normStr of
                      Nothing -> Nothing
                      Just n ->
                        let
                          n' = if isNeg && n == 0.0 && not (isNegZero n) then -n else n
                        in
                          Just n'

cpCodeAt :: Array CodePoint -> Int -> Int
cpCodeAt cps i = case Array.index cps i of
  Nothing -> -1
  Just cp -> fromEnum cp

skipWsCps :: Array CodePoint -> Int -> Int -> Int
skipWsCps cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise = case cpCodeAt cps i of
        32 -> Loop (i + 1)
        9 -> Loop (i + 1)
        10 -> Loop (i + 1)
        13 -> Loop (i + 1)
        _ -> Done i

trimWsEndCps :: Array CodePoint -> Int -> Int
trimWsEndCps cps len = tailRec go len
  where
  go i
    | i <= 0 = Done 0
    | otherwise = case cpCodeAt cps (i - 1) of
        32 -> Loop (i - 1)
        9 -> Loop (i - 1)
        10 -> Loop (i - 1)
        13 -> Loop (i - 1)
        _ -> Done i

scanDigitsCps :: Array CodePoint -> Int -> Int -> Int
scanDigitsCps cps len start = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise =
        let c = cpCodeAt cps i in
        if c >= 48 && c <= 57 then Loop (i + 1) else Done i

stripLeadingZeros :: String -> String
stripLeadingZeros s =
  let
    len = CU.length s
    firstNonZero = tailRec go 0
  in
    if firstNonZero >= len then "0"
    else CU.drop firstNonZero s
  where
  len0 = CU.length s
  go i
    | i >= len0 = Done i
    | CU.slice i (i + 1) s == "0" = Loop (i + 1)
    | otherwise = Done i

checkArrPath :: JValue -> Either String Unit
checkArrPath = case _ of
  JArr _ -> Right unit
  v -> Left ("Path must be specified as array, not " <> jqType v)

expectArrOrNull :: JValue -> Either String (Array JValue)
expectArrOrNull = case _ of
  JNull -> Right []
  JArr a -> Right a
  v -> Left ("Expected array, got " <> jqType v)

utf8Length :: String -> Int
utf8Length s = Array.foldl (\acc cp -> acc + cpUtf8Bytes (fromEnum cp)) 0 (CP.toCodePointArray s)
  where
  cpUtf8Bytes c
    | c <= 127 = 1
    | c <= 2047 = 2
    | c <= 65535 = 3
    | otherwise = 4

-- | `contains` / `inside` semantics matching jq.
-- | Top-level type mismatches error; nested array/object element type mismatches return false.
jqContains :: JValue -> JValue -> Either String JValue
jqContains a b = case a, b of
  JNull, JNull -> Right (JBool true)
  JBool x, JBool y -> Right (JBool (x == y))
  JNum x, JNum y -> Right (JBool (jqEq (JNum x) (JNum y)))
  JStr x, JStr y -> Right (JBool (CU.contains (Pattern y) x))
  JArr xs, JArr ys -> Right (JBool (jqContainsArr xs ys))
  JObj xs, JObj ys -> Right (JBool (jqContainsObj xs ys))
  _, _ -> Left (typeErrBin "cannot have their containment checked" a b)

jqContainsNested :: JValue -> JValue -> Boolean
jqContainsNested a b = case a, b of
  JNull, JNull -> true
  JBool x, JBool y -> x == y
  JNum x, JNum y -> jqEq (JNum x) (JNum y)
  JStr x, JStr y -> CU.contains (Pattern y) x
  JArr xs, JArr ys -> jqContainsArr xs ys
  JObj xs, JObj ys -> jqContainsObj xs ys
  _, _ -> false

jqContainsArr :: Array JValue -> Array JValue -> Boolean
jqContainsArr xs ys = Array.all (\y -> Array.any (\x -> jqContainsNested x y) xs) ys

jqContainsObj :: Array (Tuple String JValue) -> Array (Tuple String JValue) -> Boolean
jqContainsObj xs ys = Array.all (\(Tuple k vy) -> case objLookup k xs of
  Nothing -> false
  Just vx -> jqContainsNested vx vy) ys

evalIndices :: JValue -> JValue -> Either String JValue
evalIndices needle haystack = case haystack, needle of
  JNull, JStr _ -> Right JNull
  JNull, JNum _ -> Right JNull
  JNull, JObj _ -> Right JNull
  JObj pairs, JStr k -> Right (fromMaybe JNull (objLookup k pairs))
  JStr s, JStr sub -> Right (JArr (map (\i -> JNum (Int.toNumber i)) (findSubstringIndices sub s)))
  JArr arr, JArr sub -> Right (JArr (map (\i -> JNum (Int.toNumber i)) (findSubarrayIndices sub arr)))
  JArr arr, elem -> Right (JArr (map (\i -> JNum (Int.toNumber i)) (findElemIndices elem arr)))
  _, _ -> Left ("Cannot find indices of " <> jqType needle <> " in " <> jqType haystack)

findSubstringIndices :: String -> String -> Array Int
findSubstringIndices sub s =
  let
    sCps = CP.toCodePointArray s
    subCps = CP.toCodePointArray sub
    sLen = Array.length sCps
    subLen = Array.length subCps
  in
    if subLen == 0 || subLen > sLen then []
    else tailRec (go sCps subCps sLen subLen) { i: 0, acc: Nil }
  where
  go sCps subCps sLen subLen st
    | st.i + subLen > sLen = Done (Array.fromFoldable (List.reverse st.acc))
    | otherwise =
        let
          acc' = if sliceMatchesCp sCps subCps st.i subLen then Cons st.i st.acc else st.acc
        in
          Loop { i: st.i + 1, acc: acc' }

sliceMatchesCp :: Array CodePoint -> Array CodePoint -> Int -> Int -> Boolean
sliceMatchesCp hay needle start nLen = tailRec go 0
  where
  go j
    | j >= nLen = Done true
    | Array.index hay (start + j) == Array.index needle j = Loop (j + 1)
    | otherwise = Done false

findSubarrayIndices :: Array JValue -> Array JValue -> Array Int
findSubarrayIndices sub arr =
  let
    aLen = Array.length arr
    sLen = Array.length sub
  in
    if sLen == 0 || sLen > aLen then []
    else tailRec (go arr sub aLen sLen) { i: 0, acc: Nil }
  where
  go a s aLen sLen st
    | st.i + sLen > aLen = Done (Array.fromFoldable (List.reverse st.acc))
    | otherwise =
        let
          acc' = if sliceMatchesVal a s st.i sLen then Cons st.i st.acc else st.acc
        in
          Loop { i: st.i + 1, acc: acc' }

sliceMatchesVal :: Array JValue -> Array JValue -> Int -> Int -> Boolean
sliceMatchesVal hay needle start nLen = tailRec go 0
  where
  go j
    | j >= nLen = Done true
    | otherwise = case Array.index hay (start + j), Array.index needle j of
        Just x, Just y | jqEq x y -> Loop (j + 1)
        _, _ -> Done false

findElemIndices :: JValue -> Array JValue -> Array Int
findElemIndices elem arr = tailRec go { i: 0, acc: Nil }
  where
  len = Array.length arr
  go st
    | st.i >= len = Done (Array.fromFoldable (List.reverse st.acc))
    | otherwise = case Array.index arr st.i of
        Just x | jqEq x elem -> Loop { i: st.i + 1, acc: Cons st.i st.acc }
        _ -> Loop { i: st.i + 1, acc: st.acc }

bsearchLoop :: Array JValue -> JValue -> Int
bsearchLoop arr target = tailRec go { lo: 0, hi: Array.length arr }
  where
  go st
    | st.lo >= st.hi = Done (-1 - st.lo)
    | otherwise =
        let
          mid = st.lo + (st.hi - st.lo) / 2
        in
          case Array.index arr mid of
            Nothing -> Done (-1 - st.lo)
            Just v -> case jqCompare target v of
              EQ -> Done mid
              LT -> Loop { lo: st.lo, hi: mid }
              GT -> Loop { lo: mid + 1, hi: st.hi }

-- | Format strings: @text, @json, @html, @uri, @csv, @tsv, @sh, @base64, @base64d.
evalFormat :: String -> JValue -> Either String JValue
evalFormat fmt val = case fmt of
  "text" -> Right (JStr (valueToString val))
  "json" -> Right (JStr (stringifyJson val))
  "html" -> Right (JStr (escapeHtml (valueToString val)))
  "uri" -> Right (JStr (escapeUri (valueToString val)))
  "csv" -> formatCsv val
  "tsv" -> formatTsv val
  "sh" -> formatSh val
  "base64" -> Right (JStr (base64Encode (stringToUtf8Bytes (valueToString val))))
  "base64d" -> case val of
    JStr s -> case base64Decode s of
      Left err -> Left err
      Right bytes -> Right (JStr (utf8BytesToString bytes))
    _ -> Left ("@base64d requires a string, not " <> jqType val)
  _ -> Left ("Format @" <> fmt <> " is not defined")

escapeHtml :: String -> String
escapeHtml s =
  SC.joinWith "" (map esc (CP.toCodePointArray s))
  where
  esc cp = case fromEnum cp of
    60 -> "&lt;"
    62 -> "&gt;"
    38 -> "&amp;"
    39 -> "&apos;"
    34 -> "&quot;"
    _ -> CP.singleton cp

escapeUri :: String -> String
escapeUri s =
  SC.joinWith "" (map escByte (stringToUtf8Bytes s))
  where
  escByte b
    | (b >= 65 && b <= 90) || (b >= 97 && b <= 122) || (b >= 48 && b <= 57)
        || b == 45 || b == 95 || b == 46 || b == 126 =
        CP.singleton (cpOf b)
    | otherwise = "%" <> hexUpper (b / 16) <> hexUpper (mod b 16)

hexUpper :: Int -> String
hexUpper d = case d of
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
  10 -> "A"
  11 -> "B"
  12 -> "C"
  13 -> "D"
  14 -> "E"
  15 -> "F"
  _ -> "0"

formatCsv :: JValue -> Either String JValue
formatCsv = case _ of
  JArr arr -> do
    cells <- traverseEither csvCell arr
    Right (JStr (Array.intercalate "," cells))
  v -> Left (jqType v <> " cannot be csv-formatted, only array")
  where
  csvCell = case _ of
    JNull -> Right ""
    JBool true -> Right "true"
    JBool false -> Right "false"
    JNum n -> Right (formatNumber n)
    JStr s -> Right ("\"" <> SC.replaceAll (Pattern "\"") (Replacement "\"\"") s <> "\"")
    v -> Left (jqType v <> " is not valid in a csv row")

formatTsv :: JValue -> Either String JValue
formatTsv = case _ of
  JArr arr -> do
    cells <- traverseEither tsvCell arr
    Right (JStr (Array.intercalate "\t" cells))
  v -> Left (jqType v <> " cannot be tsv-formatted, only array")
  where
  tsvCell = case _ of
    JNull -> Right ""
    JBool true -> Right "true"
    JBool false -> Right "false"
    JNum n -> Right (formatNumber n)
    JStr s -> Right (SC.joinWith "" (map escTsv (CP.toCodePointArray s)))
    v -> Left (jqType v <> " is not valid in a tsv row")
  escTsv cp = case fromEnum cp of
    0 -> "\\0"
    9 -> "\\t"
    10 -> "\\n"
    13 -> "\\r"
    92 -> "\\\\"
    _ -> CP.singleton cp

formatSh :: JValue -> Either String JValue
formatSh = case _ of
  JArr arr -> do
    parts <- traverseEither shScalar arr
    Right (JStr (Array.intercalate " " parts))
  v -> do
    s <- shScalar v
    Right (JStr s)
  where
  shScalar = case _ of
    JNull -> Right "null"
    JBool true -> Right "true"
    JBool false -> Right "false"
    JNum n -> Right (formatNumber n)
    JStr s -> Right ("'" <> SC.replaceAll (Pattern "'") (Replacement "'\\''") s <> "'")
    v -> Left (jqType v <> " (" <> stringifyJson v <> ") can not be escaped for shell")

stringToUtf8Bytes :: String -> Array Int
stringToUtf8Bytes s = Array.concatMap encodeCp (CP.toCodePointArray s)
  where
  encodeCp cp =
    let
      c = fromEnum cp
    in
      if c <= 127 then [ c ]
      else if c <= 2047 then
        [ 192 .|. (c `zshr` 6)
        , 128 .|. (c .&. 63)
        ]
      else if c <= 65535 then
        [ 224 .|. (c `zshr` 12)
        , 128 .|. ((c `zshr` 6) .&. 63)
        , 128 .|. (c .&. 63)
        ]
      else
        [ 240 .|. (c `zshr` 18)
        , 128 .|. ((c `zshr` 12) .&. 63)
        , 128 .|. ((c `zshr` 6) .&. 63)
        , 128 .|. (c .&. 63)
        ]

-- | Strict RFC 3629 maximal-subpart UTF-8 decoder: replaces invalid/overlong/surrogate
-- | byte sequences with U+FFFD (65533) rather than emitting NUL, spaces, or lone surrogates.
utf8BytesToString :: Array Int -> String
utf8BytesToString bytes =
  let
    len = Array.length bytes
    cps = tailRec (go len) { i: 0, acc: Nil }
  in
    CP.fromCodePointArray (Array.fromFoldable (List.reverse cps))
  where
  bAt i = fromMaybe 0 (Array.index bytes i)
  isCont b = b >= 128 && b <= 191
  fffd = cpOf 65533
  go len st
    | st.i >= len = Done st.acc
    | otherwise =
        let
          b0 = bAt st.i
        in
          if b0 >= 0 && b0 < 128 then
            Loop { i: st.i + 1, acc: Cons (cpOf b0) st.acc }
          else if b0 >= 194 && b0 <= 223 then
            if st.i + 1 < len && isCont (bAt (st.i + 1)) then
              let
                cp = ((b0 .&. 31) `shl` 6) .|. (bAt (st.i + 1) .&. 63)
              in
                Loop { i: st.i + 2, acc: Cons (cpOf cp) st.acc }
            else
              Loop { i: st.i + 1, acc: Cons fffd st.acc }
          else if b0 >= 224 && b0 <= 239 then
            let
              b1 = bAt (st.i + 1)
              validB1 =
                if b0 == 224 then b1 >= 160 && b1 <= 191
                else if b0 == 237 then b1 >= 128 && b1 <= 159
                else isCont b1
            in
              if st.i + 1 < len && validB1 then
                if st.i + 2 < len && isCont (bAt (st.i + 2)) then
                  let
                    cp = ((b0 .&. 15) `shl` 12) .|. ((b1 .&. 63) `shl` 6) .|. (bAt (st.i + 2) .&. 63)
                  in
                    Loop { i: st.i + 3, acc: Cons (cpOf cp) st.acc }
                else
                  Loop { i: st.i + 2, acc: Cons fffd st.acc }
              else
                Loop { i: st.i + 1, acc: Cons fffd st.acc }
          else if b0 >= 240 && b0 <= 244 then
            let
              b1 = bAt (st.i + 1)
              validB1 =
                if b0 == 240 then b1 >= 144 && b1 <= 191
                else if b0 == 244 then b1 >= 128 && b1 <= 143
                else isCont b1
            in
              if st.i + 1 < len && validB1 then
                if st.i + 2 < len && isCont (bAt (st.i + 2)) then
                  if st.i + 3 < len && isCont (bAt (st.i + 3)) then
                    let
                      cp = ((b0 .&. 7) `shl` 18) .|. ((b1 .&. 63) `shl` 12) .|. ((bAt (st.i + 2) .&. 63) `shl` 6) .|. (bAt (st.i + 3) .&. 63)
                    in
                      Loop { i: st.i + 4, acc: Cons (cpOf cp) st.acc }
                  else
                    Loop { i: st.i + 3, acc: Cons fffd st.acc }
                else
                  Loop { i: st.i + 2, acc: Cons fffd st.acc }
              else
                Loop { i: st.i + 1, acc: Cons fffd st.acc }
          else
            Loop { i: st.i + 1, acc: Cons fffd st.acc }

b64Alphabet :: Array CodePoint
b64Alphabet = CP.toCodePointArray "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

b64Char :: Int -> CodePoint
b64Char idx = fromMaybe (cpOf 65) (Array.index b64Alphabet idx)

base64Encode :: Array Int -> String
base64Encode bytes =
  let
    len = Array.length bytes
    cps = tailRec (go len) { i: 0, acc: Nil }
  in
    CP.fromCodePointArray (Array.fromFoldable (List.reverse cps))
  where
  bAt i = fromMaybe 0 (Array.index bytes i)
  eqCp = cpOf 61
  go len st
    | st.i >= len = Done st.acc
    | otherwise =
        let
          b0 = bAt st.i
          rem = len - st.i
          b1 = if rem >= 2 then bAt (st.i + 1) else 0
          b2 = if rem >= 3 then bAt (st.i + 2) else 0
          c0 = b64Char (b0 `zshr` 2)
          c1 = b64Char (((b0 .&. 3) `shl` 4) .|. (b1 `zshr` 4))
          c2 = if rem >= 2 then b64Char (((b1 .&. 15) `shl` 2) .|. (b2 `zshr` 6)) else eqCp
          c3 = if rem >= 3 then b64Char (b2 .&. 63) else eqCp
        in
          Loop { i: st.i + 3, acc: Cons c3 (Cons c2 (Cons c1 (Cons c0 st.acc))) }

base64Decode :: String -> Either String (Array Int)
base64Decode s =
  let
    cps = CP.toCodePointArray s
    len = Array.length cps
  in
    if mod len 4 /= 0 then Left "Invalid base64 length"
    else tailRec (go cps len) { i: 0, acc: Nil }
  where
  valAt cps i = case Array.index cps i of
    Nothing -> -1
    Just cp ->
      let c = fromEnum cp in
      if c >= 65 && c <= 90 then c - 65
      else if c >= 97 && c <= 122 then c - 71
      else if c >= 48 && c <= 57 then c + 4
      else if c == 43 then 62
      else if c == 47 then 63
      else if c == 61 then -2
      else -1
  go cps len st
    | st.i >= len = Done (Right (Array.fromFoldable (List.reverse st.acc)))
    | otherwise =
        let
          v0 = valAt cps st.i
          v1 = valAt cps (st.i + 1)
          v2 = valAt cps (st.i + 2)
          v3 = valAt cps (st.i + 3)
          isLastBlock = st.i + 4 == len
        in
          if v0 < 0 || v1 < 0 || v2 == -1 || v3 == -1 then
            Done (Left "Invalid base64 character")
          else if (v2 == -2 || v3 == -2) && not isLastBlock then
            Done (Left "Invalid mid-string base64 padding")
          else if v2 == -2 && v3 /= -2 then
            Done (Left "Invalid base64 padding")
          else
            let
              b0 = (v0 `shl` 2) .|. (v1 `zshr` 4)
              acc1 = Cons b0 st.acc
              acc2 = if v2 == -2 then acc1 else Cons (((v1 .&. 15) `shl` 4) .|. (v2 `zshr` 2)) acc1
              acc3 = if v3 == -2 || v2 == -2 then acc2 else Cons (((v2 .&. 3) `shl` 6) .|. v3) acc2
            in
              Loop { i: st.i + 4, acc: acc3 }

-- | Stack-safe Either traversal helpers.
traverseEither :: forall a b. (a -> Either String b) -> Array a -> Either String (Array b)
traverseEither f arr = go 0 Nil
  where
  len = Array.length arr
  go i acc
    | i >= len = Right (Array.fromFoldable (List.reverse acc))
    | otherwise = case f (unsafeIdx arr i) of
        Left err -> Left err
        Right y -> go (i + 1) (Cons y acc)

foldEither :: forall a b. (b -> a -> Either String b) -> b -> Array a -> Either String b
foldEither f init arr = go 0 init
  where
  len = Array.length arr
  go i acc
    | i >= len = Right acc
    | otherwise = case f acc (unsafeIdx arr i) of
        Left err -> Left err
        Right acc' -> go (i + 1) acc'
