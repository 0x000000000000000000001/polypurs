module Jinja.Value
  ( JVal(..)
  , LoopState
  , MacroClosure
  , escapeHtml
  , formatPyFloat
  , isNegZero
  , isTruthy
  , valToString
  , valToRepr
  , valToJson
  , valEq
  , valCompare
  , dictLookup
  , dictSet
  , dictHas
  , mkDict
  , reprString
  , padHex4
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Number as Number
import Data.String as String
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Jinja.Ast (Expr, Node)
import Partial.Unsafe (unsafePartial)

type LoopState =
  { index0 :: Int
  , length :: Int
  , items :: Array JVal
  }

type MacroClosure =
  { name :: String
  , params :: Array (Tuple String (Maybe Expr))
  , body :: Array Node
  , capturedEnv :: Array (Tuple String JVal)
  }

data JVal
  = JNull
  | JUndefined
  | JBool Boolean
  | JInt Int
  | JFloat Number
  | JString String
  | JMarkup String
  | JList (Array JVal)
  | JDict (Array (Tuple String JVal)) (Map String JVal)
  | JLoop LoopState
  | JMacro MacroClosure
  | JError String

mkDict :: Array (Tuple String JVal) -> JVal
mkDict ps = JDict ps (Array.foldl (\m (Tuple k v) -> Map.insert k v m) Map.empty ps)

-- | IEEE-754 negative zero detection without division by zero.
isNegZero :: Number -> Boolean
isNegZero x = x == 0.0 && Number.atan2 x (-1.0) < 0.0

-- | Format a float matching CPython str(float) semantics (e.g. 3.0 -> "3.0").
formatPyFloat :: Number -> String
formatPyFloat x
  | Number.isNaN x = "nan"
  | not (Number.isFinite x) = if x < 0.0 then "-inf" else "inf"
  | isNegZero x = "-0.0"
  | otherwise =
      let
        raw = show x
      in
        if isJust (CU.indexOf (Pattern ".") raw)
          || isJust (CU.indexOf (Pattern "e") raw)
          || isJust (CU.indexOf (Pattern "E") raw) then
          raw
        else
          raw <> ".0"

-- | Fast HTML escaping matching MarkupSafe / Jinja2 3.1.6:
-- | & -> &amp;, < -> &lt;, > -> &gt;, " -> &#34;, ' -> &#39;.
-- | Zero-allocation fast path when no escapable characters are present.
escapeHtml :: String -> String
escapeHtml s
  | CU.length s == 0 = s
  | not (needsHtmlEscape s) = s
  | otherwise = escapeHtmlSlow s

needsHtmlEscape :: String -> Boolean
needsHtmlEscape s =
  isJust (CU.indexOf (Pattern "&") s)
    || isJust (CU.indexOf (Pattern "<") s)
    || isJust (CU.indexOf (Pattern ">") s)
    || isJust (CU.indexOf (Pattern "\"") s)
    || isJust (CU.indexOf (Pattern "'") s)

escapeHtmlSlow :: String -> String
escapeHtmlSlow s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      runStartRef <- STRef.new 0
      ST.for 0 len \i -> do
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        let
          esc = case c of
            0x26 -> Just "&amp;"
            0x3C -> Just "&lt;"
            0x3E -> Just "&gt;"
            0x22 -> Just "&#34;"
            0x27 -> Just "&#39;"
            _ -> Nothing
        case esc of
          Nothing -> pure unit
          Just rep -> do
            rs <- STRef.read runStartRef
            when (i > rs) (void (STArray.push (CU.slice rs i s) out))
            _ <- STArray.push rep out
            void (STRef.write (i + 1) runStartRef)
      rs <- STRef.read runStartRef
      when (len > rs) (void (STArray.push (CU.slice rs len s) out))
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

isTruthy :: JVal -> Boolean
isTruthy = case _ of
  JNull -> false
  JUndefined -> false
  JBool b -> b
  JInt n -> n /= 0
  JFloat f -> f /= 0.0
  JString s -> s /= ""
  JMarkup s -> s /= ""
  JList xs -> Array.length xs > 0
  JDict ps _ -> Array.length ps > 0
  JLoop _ -> true
  JMacro _ -> true
  JError _ -> false

valToString :: JVal -> String
valToString = case _ of
  JNull -> "None"
  JUndefined -> ""
  JBool true -> "True"
  JBool false -> "False"
  JInt n -> show n
  JFloat f -> formatPyFloat f
  JString s -> s
  JMarkup s -> s
  JList xs -> "[" <> String.joinWith ", " (map valToRepr xs) <> "]"
  JDict ps _ -> "{" <> String.joinWith ", " (map fmtPair ps) <> "}"
  JLoop l -> "<LoopContext " <> show (l.index0 + 1) <> "/" <> show l.length <> ">"
  JMacro m -> "<Macro " <> reprString m.name <> ">"
  JError msg -> "<Error " <> msg <> ">"
  where
  fmtPair (Tuple k v) = reprString k <> ": " <> valToRepr v

valToRepr :: JVal -> String
valToRepr = case _ of
  JString s -> reprString s
  JMarkup s -> reprString s
  other -> valToString other

reprString :: String -> String
reprString s =
  let
    hasSingle = isJust (CU.indexOf (Pattern "'") s)
    hasDouble = isJust (CU.indexOf (Pattern "\"") s)
    quote = if hasSingle && not hasDouble then "\"" else "'"
    quoteCode = if hasSingle && not hasDouble then 0x22 else 0x27
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      _ <- STArray.push quote out
      runStartRef <- STRef.new 0
      ST.for 0 len \i -> do
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        let
          esc =
            if c == 0x5C then Just "\\\\"
            else if c == quoteCode then Just ("\\" <> quote)
            else if c == 0x0A then Just "\\n"
            else if c == 0x0D then Just "\\r"
            else if c == 0x09 then Just "\\t"
            else Nothing
        case esc of
          Nothing -> pure unit
          Just rep -> do
            rs <- STRef.read runStartRef
            when (i > rs) (void (STArray.push (CU.slice rs i s) out))
            _ <- STArray.push rep out
            void (STRef.write (i + 1) runStartRef)
      rs <- STRef.read runStartRef
      when (len > rs) (void (STArray.push (if rs == 0 then s else CU.slice rs len s) out))
      _ <- STArray.push quote out
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

-- | HTML-safe JSON serialization matching Jinja2's `tojson` filter.
valToJson :: JVal -> String
valToJson val =
  ST.run do
    out <- STArray.new
    writeJson out val
    parts <- STArray.unsafeFreeze out
    pure (String.joinWith "" parts)

writeJson :: forall r. STArray.STArray r String -> JVal -> ST.ST r Unit
writeJson out = case _ of
  JNull -> void (STArray.push "null" out)
  JUndefined -> void (STArray.push "null" out)
  JBool true -> void (STArray.push "true" out)
  JBool false -> void (STArray.push "false" out)
  JInt n -> void (STArray.push (show n) out)
  JFloat f -> void (STArray.push (formatPyFloat f) out)
  JString s -> writeJsonString out s
  JMarkup s -> writeJsonString out s
  JList xs -> do
    _ <- STArray.push "[" out
    let len = Array.length xs
    ST.for 0 len \i -> do
      when (i > 0) (void (STArray.push ", " out))
      writeJson out (unsafePartial (Array.unsafeIndex xs i))
    void (STArray.push "]" out)
  JDict ps _ -> do
    _ <- STArray.push "{" out
    let sorted = Array.sortBy (\(Tuple k1 _) (Tuple k2 _) -> compare k1 k2) ps
    let len = Array.length sorted
    ST.for 0 len \i -> do
      when (i > 0) (void (STArray.push ", " out))
      let Tuple k v = unsafePartial (Array.unsafeIndex sorted i)
      writeJsonString out k
      _ <- STArray.push ": " out
      writeJson out v
    void (STArray.push "}" out)
  JLoop _ -> void (STArray.push "null" out)
  JMacro _ -> void (STArray.push "null" out)
  JError _ -> void (STArray.push "null" out)

writeJsonString :: forall r. STArray.STArray r String -> String -> ST.ST r Unit
writeJsonString out s = do
  let cs = CU.toCharArray s
  let len = Array.length cs
  _ <- STArray.push "\"" out
  runStartRef <- STRef.new 0
  ST.for 0 len \i -> do
    let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
    let
      esc =
        if c == 0x22 then Just "\\\""
        else if c == 0x5C then Just "\\\\"
        else if c == 0x08 then Just "\\b"
        else if c == 0x0C then Just "\\f"
        else if c == 0x0A then Just "\\n"
        else if c == 0x0D then Just "\\r"
        else if c == 0x09 then Just "\\t"
        else if c == 0x3C then Just "\\u003c"
        else if c == 0x3E then Just "\\u003e"
        else if c == 0x26 then Just "\\u0026"
        else if c == 0x27 then Just "\\u0027"
        else if c < 0x20 then Just ("\\u" <> padHex4 c)
        else Nothing
    case esc of
      Nothing -> pure unit
      Just rep -> do
        rs <- STRef.read runStartRef
        when (i > rs) (void (STArray.push (CU.slice rs i s) out))
        _ <- STArray.push rep out
        void (STRef.write (i + 1) runStartRef)
  rs <- STRef.read runStartRef
  when (len > rs) (void (STArray.push (if rs == 0 then s else CU.slice rs len s) out))
  void (STArray.push "\"" out)

padHex4 :: Int -> String
padHex4 n =
  let
    h = Int.toStringAs Int.hexadecimal n
    d = 4 - CU.length h
  in
    if d <= 0 then h
    else if d == 1 then "0" <> h
    else if d == 2 then "00" <> h
    else "000" <> h

toNumMaybe :: JVal -> Maybe Number
toNumMaybe = case _ of
  JInt n -> Just (Int.toNumber n)
  JFloat f -> Just f
  JBool true -> Just 1.0
  JBool false -> Just 0.0
  _ -> Nothing

toStrMaybe :: JVal -> Maybe String
toStrMaybe = case _ of
  JString s -> Just s
  JMarkup s -> Just s
  _ -> Nothing

valEq :: JVal -> JVal -> Boolean
valEq a b = case a, b of
  JNull, JNull -> true
  JUndefined, JUndefined -> true
  JInt x, JInt y -> x == y
  JBool x, JBool y -> x == y
  JString x, JString y -> x == y
  JMarkup x, JMarkup y -> x == y
  JString x, JMarkup y -> x == y
  JMarkup x, JString y -> x == y
  JList xs, JList ys ->
    Array.length xs == Array.length ys && arrayEq xs ys
  JDict ps _, JDict _ qm ->
    Array.length ps == Map.size qm && dictEqMap ps qm
  _, _ ->
    case toNumMaybe a, toNumMaybe b of
      Just x, Just y -> x == y
      _, _ -> false
  where
  arrayEq xs ys = tailRec go 0
    where
    len = Array.length xs
    go i
      | i >= len = Done true
      | valEq (unsafePartial (Array.unsafeIndex xs i)) (unsafePartial (Array.unsafeIndex ys i)) = Loop (i + 1)
      | otherwise = Done false

  dictEqMap ps qm = tailRec go 0
    where
    len = Array.length ps
    go i
      | i >= len = Done true
      | otherwise =
          let Tuple k v = unsafePartial (Array.unsafeIndex ps i)
          in case Map.lookup k qm of
            Nothing -> Done false
            Just v2 -> if valEq v v2 then Loop (i + 1) else Done false

valCompare :: JVal -> JVal -> Ordering
valCompare a b = case a, b of
  JInt x, JInt y -> compare x y
  _, _ ->
    case toNumMaybe a, toNumMaybe b of
      Just x, Just y -> compare x y
      _, _ ->
        case toStrMaybe a, toStrMaybe b of
          Just x, Just y -> compare x y
          _, _ ->
            case a, b of
              JList xs, JList ys -> compareLists xs ys
              _, _ -> compare (valToString a) (valToString b)
  where
  compareLists xs ys = tailRec go 0
    where
    lx = Array.length xs
    ly = Array.length ys
    go i
      | i >= lx && i >= ly = Done EQ
      | i >= lx = Done LT
      | i >= ly = Done GT
      | otherwise =
          case valCompare (unsafePartial (Array.unsafeIndex xs i)) (unsafePartial (Array.unsafeIndex ys i)) of
            EQ -> Loop (i + 1)
            ord -> Done ord

dictLookup :: String -> Array (Tuple String JVal) -> Maybe JVal
dictLookup key ps = tailRec go 0
  where
  len = Array.length ps
  go i
    | i >= len = Done Nothing
    | otherwise =
        let Tuple k v = unsafePartial (Array.unsafeIndex ps i)
        in if k == key then Done (Just v) else Loop (i + 1)

dictHas :: String -> Array (Tuple String JVal) -> Boolean
dictHas key ps = isJust (dictLookup key ps)

dictSet :: String -> JVal -> Array (Tuple String JVal) -> Array (Tuple String JVal)
dictSet key val ps =
  let
    len = Array.length ps
  in
    ST.run do
      out <- STArray.new
      foundRef <- STRef.new false
      ST.for 0 len \i -> do
        let pair@(Tuple k _) = unsafePartial (Array.unsafeIndex ps i)
        if k == key then do
          _ <- STArray.push (Tuple key val) out
          void (STRef.write true foundRef)
        else
          void (STArray.push pair out)
      found <- STRef.read foundRef
      unless found (void (STArray.push (Tuple key val) out))
      STArray.unsafeFreeze out
