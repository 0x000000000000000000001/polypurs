module Jinja.Filters
  ( applyFilter
  , applyFilter0
  , applyFilter1
  , applyTest
  , lookupAttrPath
  , lookupAttrSingle
  , toIterableArray
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number as Number
import Data.String as String
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Jinja.Value (JVal(..), escapeHtml, isTruthy, valCompare, valEq, valToJson, valToString)
import Partial.Unsafe (unsafePartial)

-- ---------------------------------------------------------------------------
-- Attribute / Iterable Helpers
-- ---------------------------------------------------------------------------

lookupAttrSingle :: String -> JVal -> JVal
lookupAttrSingle attr = case _ of
  JDict _ m -> fromMaybe JUndefined (Map.lookup attr m)
  JList xs -> case Int.fromString attr of
    Just idx ->
      let
        len = Array.length xs
        i = if idx < 0 then len + idx else idx
      in
        if i >= 0 && i < len then unsafePartial (Array.unsafeIndex xs i)
        else JUndefined
    Nothing -> JUndefined
  JLoop l -> case attr of
    "index" -> JInt (l.index0 + 1)
    "index0" -> JInt l.index0
    "revindex" -> JInt (l.length - l.index0)
    "revindex0" -> JInt (l.length - l.index0 - 1)
    "first" -> JBool (l.index0 == 0)
    "last" -> JBool (l.index0 == l.length - 1)
    "length" -> JInt l.length
    "previtem" ->
      if l.index0 > 0 then unsafePartial (Array.unsafeIndex l.items (l.index0 - 1))
      else JUndefined
    "nextitem" ->
      if l.index0 + 1 < l.length then unsafePartial (Array.unsafeIndex l.items (l.index0 + 1))
      else JUndefined
    _ -> JUndefined
  _ -> JUndefined

lookupAttrPath :: String -> JVal -> JVal
lookupAttrPath path val =
  let parts = String.split (Pattern ".") path
  in Array.foldl (\acc seg -> lookupAttrSingle seg acc) val parts

toIterableArray :: JVal -> Array JVal
toIterableArray = case _ of
  JList xs -> xs
  JDict ps _ -> map (\(Tuple k _) -> JString k) ps
  JString s -> map (\c -> JString (CU.singleton c)) (CU.toCharArray s)
  JMarkup s -> map (\c -> JString (CU.singleton c)) (CU.toCharArray s)
  _ -> []

-- ---------------------------------------------------------------------------
-- Argument Extraction Helpers
-- ---------------------------------------------------------------------------

getArg :: Int -> String -> Array JVal -> Array (Tuple String JVal) -> Maybe JVal
getArg posIdx kwName args kwargs =
  if Array.null kwargs then Array.index args posIdx
  else case lookupKw kwName kwargs of
    Just v -> Just v
    Nothing -> Array.index args posIdx

lookupKw :: String -> Array (Tuple String JVal) -> Maybe JVal
lookupKw name kwargs = tailRec go 0
  where
  len = Array.length kwargs
  go i
    | i >= len = Done Nothing
    | otherwise =
        let Tuple k v = unsafePartial (Array.unsafeIndex kwargs i)
        in if k == name then Done (Just v) else Loop (i + 1)

valAsInt :: Int -> JVal -> Int
valAsInt def = case _ of
  JInt n -> n
  JFloat f -> Int.floor f
  JBool true -> 1
  JBool false -> 0
  JString s -> fromMaybe def (Int.fromString (String.trim s))
  _ -> def

valAsNum :: Number -> JVal -> Number
valAsNum def = case _ of
  JInt n -> Int.toNumber n
  JFloat f -> f
  JBool true -> 1.0
  JBool false -> 0.0
  JString s -> fromMaybe def (Number.fromString (String.trim s))
  _ -> def

mapStrVal :: (String -> String) -> JVal -> JVal
mapStrVal f = case _ of
  JMarkup s -> JMarkup (f s)
  v -> JString (f (valToString v))

-- ---------------------------------------------------------------------------
-- Built-in Tests (is / is not)
-- ---------------------------------------------------------------------------

applyTest :: String -> JVal -> Array JVal -> Array (Tuple String JVal) -> Either String Boolean
applyTest name val args kwargs = case name of
  "defined" -> Right (case val of
    JUndefined -> false
    _ -> true)
  "undefined" -> Right (case val of
    JUndefined -> true
    _ -> false)
  "none" -> Right (case val of
    JNull -> true
    _ -> false)
  "even" -> Right (case val of
    JInt n -> (n `mod` 2) == 0
    JBool b -> not b
    _ -> false)
  "odd" -> Right (case val of
    JInt n -> (n `mod` 2) /= 0
    JBool b -> b
    _ -> false)
  "divisibleby" ->
    let d = maybeInt 0 (Array.index args 0)
    in Right (if d == 0 then false else case val of
      JInt n -> (n `mod` d) == 0
      _ -> false)
  "string" -> Right (case val of
    JString _ -> true
    JMarkup _ -> true
    _ -> false)
  "number" -> Right (case val of
    JInt _ -> true
    JFloat _ -> true
    JBool _ -> true
    _ -> false)
  "integer" -> Right (case val of
    JInt _ -> true
    _ -> false)
  "float" -> Right (case val of
    JFloat _ -> true
    _ -> false)
  "boolean" -> Right (case val of
    JBool _ -> true
    _ -> false)
  "mapping" -> Right (case val of
    JDict _ _ -> true
    _ -> false)
  "sequence" -> Right (case val of
    JList _ -> true
    JString _ -> true
    JMarkup _ -> true
    _ -> false)
  "iterable" -> Right (case val of
    JList _ -> true
    JDict _ _ -> true
    JString _ -> true
    JMarkup _ -> true
    _ -> false)
  "truthy" -> Right (isTruthy val)
  "true" -> Right (case val of
    JBool true -> true
    _ -> false)
  "falsy" -> Right (not (isTruthy val))
  "false" -> Right (case val of
    JBool false -> true
    _ -> false)
  "escaped" -> Right (case val of
    JMarkup _ -> true
    _ -> false)
  "lower" ->
    let s = valToString val
    in Right (s /= "" && s == String.toLower s && hasAlpha s)
  "upper" ->
    let s = valToString val
    in Right (s /= "" && s == String.toUpper s && hasAlpha s)
  "eq" -> cmpTest (\o -> o == EQ) val args
  "equalto" -> cmpTest (\o -> o == EQ) val args
  "ne" -> cmpTest (\o -> o /= EQ) val args
  "lt" -> cmpTest (\o -> o == LT) val args
  "lessthan" -> cmpTest (\o -> o == LT) val args
  "le" -> cmpTest (\o -> o == LT || o == EQ) val args
  "gt" -> cmpTest (\o -> o == GT) val args
  "greaterthan" -> cmpTest (\o -> o == GT) val args
  "ge" -> cmpTest (\o -> o == GT || o == EQ) val args
  "in" -> case Array.index args 0 of
    Nothing -> Right false
    Just container -> Right (testIn val container)
  _ -> Left ("Unknown Jinja test: '" <> name <> "'")
  where
  maybeInt def mb = case mb of
    Just v -> valAsInt def v
    Nothing -> def
  cmpTest pred v as = case Array.index as 0 of
    Nothing -> Right false
    Just rhs ->
      if name == "eq" || name == "equalto" then Right (valEq v rhs)
      else if name == "ne" then Right (not (valEq v rhs))
      else Right (pred (valCompare v rhs))
  _ = kwargs

hasAlpha :: String -> Boolean
hasAlpha s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    go i
      | i >= len = Done false
      | otherwise =
          let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
          in if (c >= 0x41 && c <= 0x5A) || (c >= 0x61 && c <= 0x7A) then Done true else Loop (i + 1)
  in
    tailRec go 0

testIn :: JVal -> JVal -> Boolean
testIn needle = case _ of
  JList xs -> Array.any (valEq needle) xs
  JDict _ m -> Map.member (valToString needle) m
  JString hay -> isJust (CU.indexOf (Pattern (valToString needle)) hay)
  JMarkup hay -> isJust (CU.indexOf (Pattern (valToString needle)) hay)
  _ -> false

-- ---------------------------------------------------------------------------
-- Built-in Filters
-- ---------------------------------------------------------------------------

-- | Fast zero-argument filter dispatch (zero Array/Either allocations).
applyFilter0 :: Boolean -> String -> JVal -> JVal
applyFilter0 autoescape name val = case name of
  "escape" -> doEscape val
  "e" -> doEscape val
  "safe" -> JMarkup (valToString val)
  "upper" -> mapStrVal String.toUpper val
  "lower" -> mapStrVal String.toLower val
  "capitalize" -> mapStrVal doCapitalize val
  "title" -> mapStrVal doTitle val
  "trim" -> mapStrVal String.trim val
  "length" -> JInt (doLength val)
  "count" -> JInt (doLength val)
  "abs" -> doAbs val
  "first" -> doFirst val
  "last" -> doLast val
  "reverse" -> doReverse val
  "wordcount" -> JInt (doWordcount (valToString val))
  "list" -> JList (toIterableArray val)
  "string" -> case val of
    JMarkup s -> JMarkup s
    _ -> JString (valToString val)
  "tojson" -> JMarkup (valToJson val)
  "int" -> JInt (doInt val [] [])
  "float" -> JFloat (doFloat val [] [])
  "round" -> JFloat (doRound val [] [])
  _ -> case applyFilter autoescape name val [] [] of
    Left err -> JError err
    Right v -> v

-- | Fast single-argument filter dispatch (zero Array/Either allocations).
applyFilter1 :: Boolean -> String -> JVal -> JVal -> JVal
applyFilter1 autoescape name val arg0 = case name of
  "default" -> case val of
    JUndefined -> arg0
    _ -> val
  "d" -> case val of
    JUndefined -> arg0
    _ -> val
  "join" ->
    let
      delim = valToString arg0
      items = toIterableArray val
      anyMarkup = Array.any isMarkupVal items || isMarkupVal arg0
      joined =
        if anyMarkup then
          let
            dEsc = case arg0 of
              JMarkup ds -> ds
              _ -> escapeHtml delim
          in
            String.joinWith dEsc (map (\v -> case v of
              JMarkup ms -> ms
              other -> escapeHtml (valToString other)) items)
        else
          String.joinWith delim (map valToString items)
    in
      if anyMarkup then JMarkup joined else JString joined
  "round" ->
    let prec = valAsInt 0 arg0
    in JFloat (doRoundPrec (valAsNum 0.0 val) prec "common")
  "truncate" ->
    let
      s = valToString val
      maxLen = valAsInt 255 arg0
    in
      doTruncateFast s maxLen false "..." 5
  _ -> case applyFilter autoescape name val [ arg0 ] [] of
    Left err -> JError err
    Right v -> v
  where
  isMarkupVal = case _ of
    JMarkup _ -> true
    _ -> false

applyFilter :: Boolean -> String -> JVal -> Array JVal -> Array (Tuple String JVal) -> Either String JVal
applyFilter autoescape name val args kwargs = case name of
  "escape" -> Right (doEscape val)
  "e" -> Right (doEscape val)
  "safe" -> Right (JMarkup (valToString val))
  "upper" -> Right (mapStrVal String.toUpper val)
  "lower" -> Right (mapStrVal String.toLower val)
  "capitalize" -> Right (mapStrVal doCapitalize val)
  "title" -> Right (mapStrVal doTitle val)
  "trim" -> Right (doTrim val args kwargs)
  "replace" -> Right (doReplace val args kwargs)
  "join" -> Right (doJoin val args kwargs)
  "length" -> Right (JInt (doLength val))
  "count" -> Right (JInt (doLength val))
  "default" -> Right (doDefault val args kwargs)
  "d" -> Right (doDefault val args kwargs)
  "int" -> Right (JInt (doInt val args kwargs))
  "float" -> Right (JFloat (doFloat val args kwargs))
  "round" -> Right (JFloat (doRound val args kwargs))
  "abs" -> Right (doAbs val)
  "first" -> Right (doFirst val)
  "last" -> Right (doLast val)
  "reverse" -> Right (doReverse val)
  "sort" -> Right (doSort val args kwargs)
  "batch" -> Right (doBatch val args kwargs)
  "slice" -> Right (doSlice val args kwargs)
  "truncate" -> Right (doTruncate val args kwargs)
  "indent" -> Right (doIndent val args kwargs)
  "wordcount" -> Right (JInt (doWordcount (valToString val)))
  "list" -> Right (JList (toIterableArray val))
  "string" -> Right (case val of
    JMarkup s -> JMarkup s
    _ -> JString (valToString val))
  "map" -> doMap autoescape val args kwargs
  "select" -> doSelectReject false val args kwargs
  "reject" -> doSelectReject true val args kwargs
  "selectattr" -> doSelectRejectAttr false val args kwargs
  "rejectattr" -> doSelectRejectAttr true val args kwargs
  "tojson" -> Right (JMarkup (valToJson val))
  "attr" -> case getArg 0 "name" args kwargs of
    Just (JString a) -> Right (lookupAttrSingle a val)
    _ -> Right JUndefined
  "items" -> case val of
    JDict ps _ -> Right (JList (map (\(Tuple k v) -> JList [ JString k, v ]) ps))
    _ -> Right (JList [])
  "sum" -> Right (doSum val args kwargs)
  "min" -> Right (doMinMax false val args kwargs)
  "max" -> Right (doMinMax true val args kwargs)
  "unique" -> Right (doUnique val args kwargs)
  _ -> Left ("Unknown Jinja filter: '" <> name <> "'")

doEscape :: JVal -> JVal
doEscape = case _ of
  JMarkup s -> JMarkup s
  v -> JMarkup (escapeHtml (valToString v))

doCapitalize :: String -> String
doCapitalize s =
  if CU.length s == 0 then ""
  else String.toUpper (CU.take 1 s) <> String.toLower (CU.drop 1 s)

-- | Exact Jinja2 do_title: splits on `([-\s({\[<]+)` and capitalizes each chunk.
doTitle :: String -> String
doTitle s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    if len == 0 then ""
    else
      ST.run do
        out <- STArray.new
        startRef <- STRef.new 0
        inSepRef <- STRef.new (isTitleSep (toCharCode (unsafePartial (Array.unsafeIndex cs 0))))
        ST.for 1 len \i -> do
          let sep = isTitleSep (toCharCode (unsafePartial (Array.unsafeIndex cs i)))
          curSep <- STRef.read inSepRef
          when (sep /= curSep) do
            st <- STRef.read startRef
            let chunk = CU.slice st i s
            _ <- STArray.push (if curSep then chunk else doCapitalize chunk) out
            _ <- STRef.write i startRef
            void (STRef.write sep inSepRef)
        st <- STRef.read startRef
        curSep <- STRef.read inSepRef
        let lastChunk = CU.slice st len s
        _ <- STArray.push (if curSep then lastChunk else doCapitalize lastChunk) out
        parts <- STArray.unsafeFreeze out
        pure (String.joinWith "" parts)
  where
  isTitleSep c =
    c == 0x2D || c == 0x20 || c == 0x09 || c == 0x0A || c == 0x0D
      || c == 0x28 || c == 0x7B || c == 0x5B || c == 0x3C

doTrim :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doTrim val args kwargs =
  case getArg 0 "chars" args kwargs of
    Nothing -> mapStrVal String.trim val
    Just JNull -> mapStrVal String.trim val
    Just chVal ->
      let chars = valToString chVal
      in mapStrVal (trimChars chars) val

trimChars :: String -> String -> String
trimChars chars s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    isStrip c = isJust (CU.indexOf (Pattern (CU.singleton c)) chars)
    l = tailRec (\i -> if i < len && isStrip (unsafePartial (Array.unsafeIndex cs i)) then Loop (i + 1) else Done i) 0
    r = tailRec (\i -> if i > l && isStrip (unsafePartial (Array.unsafeIndex cs (i - 1))) then Loop (i - 1) else Done i) len
  in
    CU.slice l r s

doReplace :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doReplace val args kwargs =
  let
    oldStr = fromMaybe "" (map valToString (getArg 0 "old" args kwargs))
    newStr = fromMaybe "" (map valToString (getArg 1 "new" args kwargs))
    mbCount = case getArg 2 "count" args kwargs of
      Just JNull -> Nothing
      Just v -> Just (valAsInt (-1) v)
      Nothing -> Nothing
    src = valToString val
    res = case mbCount of
      Nothing -> String.replaceAll (Pattern oldStr) (Replacement newStr) src
      Just cnt -> replaceN cnt oldStr newStr src
  in
    case val of
      JMarkup _ -> JMarkup res
      _ -> JString res

replaceN :: Int -> String -> String -> String -> String
replaceN count oldStr newStr src
  | count <= 0 = src
  | oldStr == "" = src
  | otherwise =
      let
        oldLen = CU.length oldStr
        srcLen = CU.length src
      in
        ST.run do
          out <- STArray.new
          posRef <- STRef.new 0
          remRef <- STRef.new count
          ST.while
            ( do
                p <- STRef.read posRef
                r <- STRef.read remRef
                pure (r > 0 && p <= srcLen)
            )
            do
              p <- STRef.read posRef
              case CU.indexOf' (Pattern oldStr) p src of
                Nothing -> do
                  _ <- STArray.push (CU.slice p srcLen src) out
                  _ <- STRef.write (srcLen + 1) posRef
                  void (STRef.write 0 remRef)
                Just idx -> do
                  when (idx > p) (void (STArray.push (CU.slice p idx src) out))
                  _ <- STArray.push newStr out
                  _ <- STRef.write (idx + oldLen) posRef
                  void (STRef.modify (_ - 1) remRef)
          p <- STRef.read posRef
          when (p <= srcLen) (void (STArray.push (CU.slice p srcLen src) out))
          parts <- STArray.unsafeFreeze out
          pure (String.joinWith "" parts)

doJoin :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doJoin val args kwargs =
  let
    delim = fromMaybe "" (map valToString (getArg 0 "d" args kwargs))
    mbAttr = map valToString (getArg 1 "attribute" args kwargs)
    items = toIterableArray val
    projected = case mbAttr of
      Nothing -> items
      Just attr -> map (lookupAttrPath attr) items
    anyMarkup = Array.any isMarkupVal projected || case getArg 0 "d" args kwargs of
      Just (JMarkup _) -> true
      _ -> false
    joined =
      if anyMarkup then
        let
          dEsc = case getArg 0 "d" args kwargs of
            Just (JMarkup ds) -> ds
            _ -> escapeHtml delim
        in
          String.joinWith dEsc (map (\v -> case v of
            JMarkup ms -> ms
            other -> escapeHtml (valToString other)) projected)
      else
        String.joinWith delim (map valToString projected)
  in
    if anyMarkup then JMarkup joined else JString joined
  where
  isMarkupVal = case _ of
    JMarkup _ -> true
    _ -> false

doLength :: JVal -> Int
doLength = case _ of
  JList xs -> Array.length xs
  JDict ps _ -> Array.length ps
  JString s -> CU.length s
  JMarkup s -> CU.length s
  _ -> 0

doDefault :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doDefault val args kwargs =
  let
    defVal = fromMaybe (JString "") (getArg 0 "default_value" args kwargs)
    useBool = maybe false isTruthy (getArg 1 "boolean" args kwargs)
  in
    case val of
      JUndefined -> defVal
      _ -> if useBool && not (isTruthy val) then defVal else val
  where
  maybe d f = case _ of
    Nothing -> d
    Just x -> f x

doInt :: JVal -> Array JVal -> Array (Tuple String JVal) -> Int
doInt val args kwargs =
  let
    defVal = case getArg 0 "default" args kwargs of
      Just v -> valAsInt 0 v
      Nothing -> 0
    base = case getArg 1 "base" args kwargs of
      Just v -> valAsInt 10 v
      Nothing -> 10
  in
    case val of
      JInt n -> n
      JFloat f -> if f >= 0.0 then Int.floor f else Int.ceil f
      JBool true -> 1
      JBool false -> 0
      JString s -> parseIntBase defVal base (String.trim s)
      JMarkup s -> parseIntBase defVal base (String.trim s)
      _ -> defVal

parseIntBase :: Int -> Int -> String -> Int
parseIntBase def base s
  | base == 10 =
      case Int.fromString s of
        Just n -> n
        Nothing -> case Number.fromString s of
          Just f -> if f >= 0.0 then Int.floor f else Int.ceil f
          Nothing -> def
  | otherwise =
      let
        neg = CU.take 1 s == "-"
        s1 = if neg || CU.take 1 s == "+" then CU.drop 1 s else s
        s2 =
          if base == 16 && (CU.take 2 s1 == "0x" || CU.take 2 s1 == "0X") then CU.drop 2 s1
          else if base == 8 && (CU.take 2 s1 == "0o" || CU.take 2 s1 == "0O") then CU.drop 2 s1
          else if base == 2 && (CU.take 2 s1 == "0b" || CU.take 2 s1 == "0B") then CU.drop 2 s1
          else s1
      in
        case Int.fromStringAs (fromMaybe Int.decimal (Int.radix base)) s2 of
          Just n -> if neg then negate n else n
          Nothing -> def

doFloat :: JVal -> Array JVal -> Array (Tuple String JVal) -> Number
doFloat val args kwargs =
  let
    defVal = case getArg 0 "default" args kwargs of
      Just v -> valAsNum 0.0 v
      Nothing -> 0.0
  in
    case val of
      JFloat f -> f
      JInt n -> Int.toNumber n
      JBool true -> 1.0
      JBool false -> 0.0
      JString s -> fromMaybe defVal (Number.fromString (String.trim s))
      JMarkup s -> fromMaybe defVal (Number.fromString (String.trim s))
      _ -> defVal

-- | Exact Jinja2 round: common (banker's round-half-to-even with FMA-safe exact bit split), ceil, floor.
doRound :: JVal -> Array JVal -> Array (Tuple String JVal) -> Number
doRound val args kwargs =
  let
    x = valAsNum 0.0 val
    prec = case getArg 0 "precision" args kwargs of
      Just v -> valAsInt 0 v
      Nothing -> 0
    method = case getArg 1 "method" args kwargs of
      Just v -> valToString v
      Nothing -> "common"
  in
    doRoundPrec x prec method

doRoundPrec :: Number -> Int -> String -> Number
doRoundPrec x prec method =
  let
    factor = Number.pow 10.0 (Int.toNumber prec)
    scaled = x * factor
    rounded = case method of
      "ceil" -> Number.ceil scaled
      "floor" -> Number.floor scaled
      _ ->
        if prec == 0 then bankersRound x 0.0
        else if prec > 0 && prec <= 10 then
          let
            fl = Number.floor scaled
            diff = scaled - fl
          in
            if diff < 0.5 then fl
            else if diff > 0.5 then fl + 1.0
            else
              -- Exact tie-breaker using FMA-safe power-of-2 floor split (identical on JS, Go/ARM64, Rust)
              let
                err = exactMulErr x factor scaled
              in
                bankersRound scaled err
        else
          bankersRound scaled 0.0
  in
    rounded / factor

-- | Compute exact rounding error (a * b - p) using FMA-safe floor-based bit splitting.
-- | Unlike Veltkamp's (c*a - (c*a - a)), Number.floor cannot be contracted to FMA on ARM64 Go.
exactMulErr :: Number -> Number -> Number -> Number
exactMulErr a b p =
  let
    absA = Number.abs a
    sA = chooseSplitScale absA
    aHi = Number.floor (a * sA) / sA
    aLo = a - aHi
    bHi = Number.floor (b / 65536.0) * 65536.0
    bLo = b - bHi
    t1 = aHi * bHi - p
    t2 = t1 + aHi * bLo
    t3 = t2 + aLo * bHi
  in
    t3 + aLo * bLo
  where
  -- Scale power of 2 so aHi keeps at most 26 significant bits
  chooseSplitScale v
    | v == 0.0 = 1.0
    | otherwise = tailRec go { cur: v, sc: 33554432.0 } -- 2^25
    where
    go { cur, sc }
      | cur >= 2.0 = Loop { cur: cur / 2.0, sc: sc / 2.0 }
      | cur < 1.0 = Loop { cur: cur * 2.0, sc: sc * 2.0 }
      | otherwise = Done sc

bankersRound :: Number -> Number -> Number
bankersRound x err =
  let
    fl = Number.floor x
    diff = x - fl
  in
    if diff < 0.5 then fl
    else if diff > 0.5 then fl + 1.0
    else if err < 0.0 then fl
    else if err > 0.0 then fl + 1.0
    else
      -- Exact half: round to even integer
      let half = fl / 2.0
      in if Number.floor half == half then fl else fl + 1.0

doAbs :: JVal -> JVal
doAbs = case _ of
  JInt n -> JInt (if n < 0 then negate n else n)
  JFloat f -> JFloat (Number.abs f)
  v -> JInt (let n = valAsInt 0 v in if n < 0 then negate n else n)

doFirst :: JVal -> JVal
doFirst = case _ of
  JList xs -> fromMaybe JUndefined (Array.index xs 0)
  JString s -> if CU.length s == 0 then JUndefined else JString (CU.take 1 s)
  JMarkup s -> if CU.length s == 0 then JUndefined else JMarkup (CU.take 1 s)
  _ -> JUndefined

doLast :: JVal -> JVal
doLast = case _ of
  JList xs -> fromMaybe JUndefined (Array.index xs (Array.length xs - 1))
  JString s ->
    let len = CU.length s
    in if len == 0 then JUndefined else JString (CU.slice (len - 1) len s)
  JMarkup s ->
    let len = CU.length s
    in if len == 0 then JUndefined else JMarkup (CU.slice (len - 1) len s)
  _ -> JUndefined

doReverse :: JVal -> JVal
doReverse = case _ of
  JList xs -> JList (Array.reverse xs)
  JString s -> JString (CU.fromCharArray (Array.reverse (CU.toCharArray s)))
  JMarkup s -> JMarkup (CU.fromCharArray (Array.reverse (CU.toCharArray s)))
  v -> JList (Array.reverse (toIterableArray v))

doSort :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doSort val args kwargs =
  let
    rev = case getArg 0 "reverse" args kwargs of
      Just v -> isTruthy v
      Nothing -> false
    caseSens = case getArg 1 "case_sensitive" args kwargs of
      Just v -> isTruthy v
      Nothing -> false
    mbAttr = case getArg 2 "attribute" args kwargs of
      Just JNull -> Nothing
      Just v -> Just (valToString v)
      Nothing -> Nothing
    items = toIterableArray val
    attrPaths = case mbAttr of
      Nothing -> []
      Just a -> map String.trim (String.split (Pattern ",") a)
    normVal v =
      if caseSens then v
      else case v of
        JString s -> JString (String.toLower s)
        JMarkup s -> JString (String.toLower s)
        _ -> v
    cmpItem a b =
      let
        ord =
          if Array.length attrPaths == 0 then
            valCompare (normVal a) (normVal b)
          else
            compareByPaths attrPaths a b
      in
        if rev then invertOrd ord else ord
    compareByPaths paths a b = tailRec go 0
      where
      plen = Array.length paths
      go i
        | i >= plen = Done EQ
        | otherwise =
            let
              p = unsafePartial (Array.unsafeIndex paths i)
              ka = normVal (lookupAttrPath p a)
              kb = normVal (lookupAttrPath p b)
            in case valCompare ka kb of
              EQ -> Loop (i + 1)
              o -> Done o
    invertOrd = case _ of
      LT -> GT
      GT -> LT
      EQ -> EQ
  in
    JList (Array.sortBy cmpItem items)

doBatch :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doBatch val args kwargs =
  let
    linecount = max 1 (case getArg 0 "linecount" args kwargs of
      Just v -> valAsInt 1 v
      Nothing -> 1)
    mbFill = case getArg 1 "fill_with" args kwargs of
      Just JNull -> Nothing
      Just JUndefined -> Nothing
      other -> other
    items = toIterableArray val
    len = Array.length items
  in
    JList (ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      ST.while ((\i -> i < len) <$> STRef.read iRef) do
        i <- STRef.read iRef
        let end = min len (i + linecount)
        let chunk = Array.slice i end items
        let
          padded = case mbFill of
            Just fillVal | Array.length chunk < linecount ->
              chunk <> Array.replicate (linecount - Array.length chunk) fillVal
            _ -> chunk
        _ <- STArray.push (JList padded) out
        void (STRef.write end iRef)
      STArray.unsafeFreeze out)

doSlice :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doSlice val args kwargs =
  let
    slices = max 1 (case getArg 0 "slices" args kwargs of
      Just v -> valAsInt 1 v
      Nothing -> 1)
    mbFill = case getArg 1 "fill_with" args kwargs of
      Just JNull -> Nothing
      Just JUndefined -> Nothing
      other -> other
    items = toIterableArray val
    len = Array.length items
    itemsPerSlice = len / slices
    slicesWithExtra = len `mod` slices
  in
    JList (ST.run do
      out <- STArray.new
      offRef <- STRef.new 0
      ST.for 0 slices \sn -> do
        off <- STRef.read offRef
        let start = off + sn * itemsPerSlice
        let off' = if sn < slicesWithExtra then off + 1 else off
        _ <- STRef.write off' offRef
        let end = off' + (sn + 1) * itemsPerSlice
        let chunk = Array.slice start end items
        let
          finalChunk = case mbFill of
            Just fillVal | sn >= slicesWithExtra -> Array.snoc chunk fillVal
            _ -> chunk
        void (STArray.push (JList finalChunk) out)
      STArray.unsafeFreeze out)

doTruncate :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doTruncate val args kwargs =
  let
    s = valToString val
    maxLen = case getArg 0 "length" args kwargs of
      Just v -> valAsInt 255 v
      Nothing -> 255
    killwords = case getArg 1 "killwords" args kwargs of
      Just v -> isTruthy v
      Nothing -> false
    endStr = case getArg 2 "end" args kwargs of
      Just v -> valToString v
      Nothing -> "..."
    leeway = case getArg 3 "leeway" args kwargs of
      Just JNull -> 5
      Just v -> valAsInt 5 v
      Nothing -> 5
  in
    doTruncateFast s maxLen killwords endStr leeway

doTruncateFast :: String -> Int -> Boolean -> String -> Int -> JVal
doTruncateFast s maxLen killwords endStr leeway =
  let
    sLen = CU.length s
    endLen = CU.length endStr
  in
    if sLen <= maxLen + leeway then
      JString s
    else
      let
        cut = max 0 (maxLen - endLen)
        prefix = CU.take cut s
      in
        if killwords then
          JString (prefix <> endStr)
        else
          case CU.lastIndexOf (Pattern " ") prefix of
            Just spIdx -> JString (CU.take spIdx prefix <> endStr)
            Nothing -> JString (prefix <> endStr)

doIndent :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doIndent val args kwargs =
  let
    indStr = case getArg 0 "width" args kwargs of
      Nothing -> "    "
      Just (JString w) -> w
      Just (JMarkup w) -> w
      Just v -> repeatSpaces (valAsInt 4 v)
    first = case getArg 1 "first" args kwargs of
      Just v -> isTruthy v
      Nothing -> false
    blank = case getArg 2 "blank" args kwargs of
      Just v -> isTruthy v
      Nothing -> false
    s = valToString val
    lines = String.split (Pattern "\n") s
    nLines = Array.length lines
    res =
      if nLines == 0 then ""
      else
        ST.run do
          out <- STArray.new
          ST.for 0 nLines \i -> do
            let line = unsafePartial (Array.unsafeIndex lines i)
            when (i > 0) (void (STArray.push "\n" out))
            if i == 0 then do
              when first (void (STArray.push indStr out))
              void (STArray.push line out)
            else if line == "" then do
              when blank (void (STArray.push indStr out))
            else do
              _ <- STArray.push indStr out
              void (STArray.push line out)
          parts <- STArray.unsafeFreeze out
          pure (String.joinWith "" parts)
  in
    case val of
      JMarkup _ -> JMarkup res
      _ -> JString res

repeatSpaces :: Int -> String
repeatSpaces n
  | n <= 0 = ""
  | n == 2 = "  "
  | n == 4 = "    "
  | otherwise =
      ST.run do
        arr <- STArray.new
        ST.for 0 n \_ -> void (STArray.push " " arr)
        parts <- STArray.unsafeFreeze arr
        pure (String.joinWith "" parts)

doWordcount :: String -> Int
doWordcount s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    isWord c =
      (c >= 0x30 && c <= 0x39)
        || (c >= 0x41 && c <= 0x5A)
        || (c >= 0x61 && c <= 0x7A)
        || c == 0x5F
        || c >= 0x80
    go { i, inWord, count }
      | i >= len = Done count
      | otherwise =
          let w = isWord (toCharCode (unsafePartial (Array.unsafeIndex cs i)))
          in
            if w && not inWord then Loop { i: i + 1, inWord: true, count: count + 1 }
            else Loop { i: i + 1, inWord: w, count }
  in
    tailRec go { i: 0, inWord: false, count: 0 }

doMap :: Boolean -> JVal -> Array JVal -> Array (Tuple String JVal) -> Either String JVal
doMap autoescape val args kwargs =
  let items = toIterableArray val
  in case lookupKw "attribute" kwargs of
    Just attrVal ->
      let
        attr = valToString attrVal
        mbDef = lookupKw "default" kwargs
        proj item =
          let v = lookupAttrPath attr item
          in case v, mbDef of
            JUndefined, Just d -> d
            _, _ -> v
      in Right (JList (map proj items))
    Nothing ->
      case Array.index args 0 of
        Just fnameVal ->
          let
            fname = valToString fnameVal
            fArgs = Array.drop 1 args
          in do
            mapped <- mapEither (\item -> applyFilter autoescape fname item fArgs kwargs) items
            Right (JList mapped)
        Nothing -> Right (JList items)

doSelectReject :: Boolean -> JVal -> Array JVal -> Array (Tuple String JVal) -> Either String JVal
doSelectReject invert val args kwargs =
  let items = toIterableArray val
  in case Array.index args 0 of
    Nothing ->
      Right (JList (Array.filter (\x -> if invert then not (isTruthy x) else isTruthy x) items))
    Just tnameVal ->
      let
        tname = valToString tnameVal
        tArgs = Array.drop 1 args
      in filterEither (\x -> do
        ok <- applyTest tname x tArgs kwargs
        Right (if invert then not ok else ok)) items

doSelectRejectAttr :: Boolean -> JVal -> Array JVal -> Array (Tuple String JVal) -> Either String JVal
doSelectRejectAttr invert val args kwargs =
  let items = toIterableArray val
  in case Array.index args 0 of
    Nothing -> Right (JList items)
    Just attrVal ->
      let attr = valToString attrVal
      in case Array.index args 1 of
        Nothing ->
          Right (JList (Array.filter (\x ->
            let ok = isTruthy (lookupAttrPath attr x)
            in if invert then not ok else ok) items))
        Just tnameVal ->
          let
            tname = valToString tnameVal
            tArgs = Array.drop 2 args
          in filterEither (\x -> do
            ok <- applyTest tname (lookupAttrPath attr x) tArgs kwargs
            Right (if invert then not ok else ok)) items

doSum :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doSum val args kwargs =
  let
    mbAttr = map valToString (getArg 0 "attribute" args kwargs)
    startVal = fromMaybe (JInt 0) (getArg 1 "start" args kwargs)
    items = toIterableArray val
    vals = case mbAttr of
      Nothing -> items
      Just a -> map (lookupAttrPath a) items
    addNum acc v = case acc, v of
      JInt a, JInt b -> JInt (a + b)
      _, _ -> JFloat (valAsNum 0.0 acc + valAsNum 0.0 v)
  in
    Array.foldl addNum startVal vals

doMinMax :: Boolean -> JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doMinMax isMax val args kwargs =
  let
    mbAttr = map valToString (getArg 1 "attribute" args kwargs)
    items = toIterableArray val
    len = Array.length items
    proj x = case mbAttr of
      Nothing -> x
      Just a -> lookupAttrPath a x
  in
    if len == 0 then JUndefined
    else
      let
        first = unsafePartial (Array.unsafeIndex items 0)
        go best x =
          let o = valCompare (proj x) (proj best)
          in if isMax then (if o == GT then x else best)
             else (if o == LT then x else best)
      in Array.foldl go first (Array.drop 1 items)

doUnique :: JVal -> Array JVal -> Array (Tuple String JVal) -> JVal
doUnique val args kwargs =
  let
    caseSens = case getArg 0 "case_sensitive" args kwargs of
      Just v -> isTruthy v
      Nothing -> false
    mbAttr = map valToString (getArg 1 "attribute" args kwargs)
    items = toIterableArray val
    len = Array.length items
    keyOf x =
      let
        v = case mbAttr of
          Nothing -> x
          Just a -> lookupAttrPath a x
      in
        if caseSens then v
        else case v of
          JString s -> JString (String.toLower s)
          JMarkup s -> JString (String.toLower s)
          _ -> v
  in
    JList (ST.run do
      out <- STArray.new
      seen <- STArray.new
      ST.for 0 len \i -> do
        let item = unsafePartial (Array.unsafeIndex items i)
        let k = keyOf item
        dup <- stAnyEq k seen
        unless dup do
          _ <- STArray.push k seen
          void (STArray.push item out)
      STArray.unsafeFreeze out)

stAnyEq :: forall r. JVal -> STArray.STArray r JVal -> ST.ST r Boolean
stAnyEq k arr = do
  len <- STArray.length arr
  idxRef <- STRef.new 0
  foundRef <- STRef.new false
  ST.while
    ( do
        i <- STRef.read idxRef
        f <- STRef.read foundRef
        pure (i < len && not f)
    )
    do
      i <- STRef.read idxRef
      mb <- STArray.peek i arr
      case mb of
        Just v | valEq k v -> void (STRef.write true foundRef)
        _ -> pure unit
      void (STRef.write (i + 1) idxRef)
  STRef.read foundRef

mapEither :: forall a b. (a -> Either String b) -> Array a -> Either String (Array b)
mapEither f xs =
  let len = Array.length xs
  in
    ST.run do
      out <- STArray.new
      errRef <- STRef.new (Nothing :: Maybe String)
      ST.for 0 len \i -> do
        e <- STRef.read errRef
        when (e == Nothing) do
          case f (unsafePartial (Array.unsafeIndex xs i)) of
            Left err -> void (STRef.write (Just err) errRef)
            Right y -> void (STArray.push y out)
      e <- STRef.read errRef
      case e of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

filterEither :: (JVal -> Either String Boolean) -> Array JVal -> Either String JVal
filterEither pred xs =
  let len = Array.length xs
  in
    ST.run do
      out <- STArray.new
      errRef <- STRef.new (Nothing :: Maybe String)
      ST.for 0 len \i -> do
        e <- STRef.read errRef
        when (e == Nothing) do
          let item = unsafePartial (Array.unsafeIndex xs i)
          case pred item of
            Left err -> void (STRef.write (Just err) errRef)
            Right true -> void (STArray.push item out)
            Right false -> pure unit
      e <- STRef.read errRef
      case e of
        Just err -> pure (Left err)
        Nothing -> (Right <<< JList) <$> STArray.unsafeFreeze out
