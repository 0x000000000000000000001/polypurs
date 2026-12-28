module Data.Yaml.Scalar
  ( resolvePlainScalar
  , parseNullScalar
  , parseBoolScalar
  , parseIntScalar
  , parseFloatScalar
  , parseDateScalar
  , applyTag
  , isSpecialPlainString
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust)
import Data.Number as Number
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Data.Yaml.Types (ParseOptions, SourcePos, YamlDate(..), YamlError(..), YamlValue(..), isNegZero)
import Partial.Unsafe (unsafePartial)

-- | Resolve an unquoted plain scalar according to YAML 1.2 Core Schema + ISO dates.
resolvePlainScalar :: ParseOptions -> String -> YamlValue
resolvePlainScalar opts s =
  case CU.charAt 0 s of
    Nothing -> YNull
    Just ch0 ->
      let c0 = toCharCode ch0
      in
        if c0 == 0x7E || c0 == 0x6E || c0 == 0x4E then
          if isJust (parseNullScalar s) then YNull else YString s
        else if c0 == 0x74 || c0 == 0x54 || c0 == 0x66 || c0 == 0x46 then
          case parseBoolScalar s of
            Just b -> YBool b
            Nothing -> YString s
        else if c0 == 0x2E then
          case parseFloatScalar s of
            Just fv -> fv
            Nothing -> YString s
        else if c0 == 0x2B || c0 == 0x2D then
          case parseIntScalar s of
            Just iv -> iv
            Nothing -> case parseFloatScalar s of
              Just fv -> fv
              Nothing -> YString s
        else if c0 >= 0x30 && c0 <= 0x39 then
          case parseIntScalar s of
            Just iv -> iv
            Nothing -> case parseFloatScalar s of
              Just fv -> fv
              Nothing ->
                if opts.parseDates then
                  case parseDateScalar s of
                    Just d -> YDate d
                    Nothing -> YString s
                else
                  YString s
        else
          YString s

-- | Check whether a string would be resolved as non-string if emitted unquoted.
isSpecialPlainString :: String -> Boolean
isSpecialPlainString s =
  case CU.charAt 0 s of
    Nothing -> true
    Just ch0 ->
      let c0 = toCharCode ch0
      in
        if c0 == 0x7E || c0 == 0x6E || c0 == 0x4E then
          isJust (parseNullScalar s)
        else if c0 == 0x74 || c0 == 0x54 || c0 == 0x66 || c0 == 0x46 then
          isJust (parseBoolScalar s)
        else if c0 == 0x2E then
          isJust (parseFloatScalar s)
        else if c0 == 0x2B || c0 == 0x2D then
          isJust (parseIntScalar s) || isJust (parseFloatScalar s)
        else if c0 >= 0x30 && c0 <= 0x39 then
          isJust (parseIntScalar s)
            || isJust (parseFloatScalar s)
            || isJust (parseDateScalar s)
        else
          false

parseNullScalar :: String -> Maybe Unit
parseNullScalar = case _ of
  "" -> Just unit
  "~" -> Just unit
  "null" -> Just unit
  "Null" -> Just unit
  "NULL" -> Just unit
  _ -> Nothing

parseBoolScalar :: String -> Maybe Boolean
parseBoolScalar = case _ of
  "true" -> Just true
  "True" -> Just true
  "TRUE" -> Just true
  "false" -> Just false
  "False" -> Just false
  "FALSE" -> Just false
  _ -> Nothing

-- | Parse YAML 1.2 Core Schema integer (decimal, 0x hex, 0o octal; signed hex/octal supported).
-- | Returns YInt if exact 32-bit signed Int, or YFloat if outside 32-bit Int bounds.
parseIntScalar :: String -> Maybe YamlValue
parseIntScalar s =
  case CU.charAt 0 s of
    Nothing -> Nothing
    Just ch0 ->
      let c0 = toCharCode ch0
      in
        if not ((c0 >= 0x30 && c0 <= 0x39) || c0 == 0x2B || c0 == 0x2D) then
          Nothing
        else
          let
            cs = CU.toCharArray s
            len = Array.length cs
            hasSign = c0 == 0x2B || c0 == 0x2D
            neg = c0 == 0x2D
            start = if hasSign then 1 else 0
          in
            if start >= len then Nothing
            else if start + 2 <= len && codeAt cs start == 0x30 && codeAt cs (start + 1) == 0x78 then
              parseRadixInt cs (start + 2) len 16 neg
            else if start + 2 <= len && codeAt cs start == 0x30 && codeAt cs (start + 1) == 0x6F then
              parseRadixInt cs (start + 2) len 8 neg
            else
              parseRadixInt cs start len 10 neg

parseRadixInt :: Array Char -> Int -> Int -> Int -> Boolean -> Maybe YamlValue
parseRadixInt cs start len base neg =
  if start >= len then Nothing
  else tailRec go { i: start, acc: 0.0 }
  where
  baseN = Int.toNumber base
  go { i, acc }
    | i >= len =
        let
          signed = if neg then negate acc else acc
        in
          Done (case Int.fromNumber signed of
            Just n -> Just (YInt n)
            Nothing -> Just (YFloat signed))
    | otherwise =
        case digitVal (codeAt cs i) base of
          Nothing -> Done Nothing
          Just d -> Loop { i: i + 1, acc: acc * baseN + Int.toNumber d }

digitVal :: Int -> Int -> Maybe Int
digitVal c base
  | c >= 0x30 && c <= 0x39 =
      let d = c - 0x30
      in if d < base then Just d else Nothing
  | base == 16 && c >= 0x61 && c <= 0x66 = Just (c - 0x61 + 10)
  | base == 16 && c >= 0x41 && c <= 0x46 = Just (c - 0x41 + 10)
  | otherwise = Nothing

-- | Parse YAML 1.2 Core Schema float: .inf, -.inf, .nan, decimal float, scientific notation.
parseFloatScalar :: String -> Maybe YamlValue
parseFloatScalar = case _ of
  ".inf" -> Just (YFloat Number.infinity)
  ".Inf" -> Just (YFloat Number.infinity)
  ".INF" -> Just (YFloat Number.infinity)
  "+.inf" -> Just (YFloat Number.infinity)
  "+.Inf" -> Just (YFloat Number.infinity)
  "+.INF" -> Just (YFloat Number.infinity)
  "-.inf" -> Just (YFloat (negate Number.infinity))
  "-.Inf" -> Just (YFloat (negate Number.infinity))
  "-.INF" -> Just (YFloat (negate Number.infinity))
  ".nan" -> Just (YFloat Number.nan)
  ".NaN" -> Just (YFloat Number.nan)
  ".NAN" -> Just (YFloat Number.nan)
  s -> parseDecimalFloat s

parseDecimalFloat :: String -> Maybe YamlValue
parseDecimalFloat s =
  case CU.charAt 0 s of
    Nothing -> Nothing
    Just ch0 ->
      let c0 = toCharCode ch0
      in
        if not ((c0 >= 0x30 && c0 <= 0x39) || c0 == 0x2B || c0 == 0x2D || c0 == 0x2E) then
          Nothing
        else
          let
            cs = CU.toCharArray s
            len = Array.length cs
            hasSign = c0 == 0x2B || c0 == 0x2D
            neg = c0 == 0x2D
            i0 = if hasSign then 1 else 0
            i1 = scanDigits cs i0 len
            intDigits = i1 - i0
            hasDot = i1 < len && codeAt cs i1 == 0x2E
            i2 = if hasDot then scanDigits cs (i1 + 1) len else i1
            fracDigits = if hasDot then i2 - (i1 + 1) else 0
            hasExp = i2 < len && (codeAt cs i2 == 0x65 || codeAt cs i2 == 0x45)
            expRes =
              if not hasExp then { ok: true, end: i2 }
              else
                let
                  e0 = i2 + 1
                  e1 =
                    if e0 < len && (codeAt cs e0 == 0x2B || codeAt cs e0 == 0x2D) then e0 + 1
                    else e0
                  e2 = scanDigits cs e1 len
                in
                  { ok: e2 > e1, end: e2 }
            validMantissa = (intDigits > 0) || (hasDot && fracDigits > 0)
            isFloatForm = hasDot || hasExp
          in
            if not (validMantissa && isFloatForm && expRes.ok && expRes.end == len) then
              Nothing
            else
              let
                normalized = normalizeFloatString s neg hasSign intDigits hasDot fracDigits
              in
                case Number.fromString normalized of
                  Nothing -> Nothing
                  Just n ->
                    if neg && n == 0.0 then
                      Just (YFloat (if isNegZero n then n else negate n))
                    else Just (YFloat n)

-- | Normalize YAML float forms like "+.5" or "5." into standard IEEE decimal notation
-- | accepted uniformly by Number.fromString across all backends.
normalizeFloatString :: String -> Boolean -> Boolean -> Int -> Boolean -> Int -> String
normalizeFloatString s neg hasSign intDigits hasDot fracDigits =
  let
    body = if hasSign then CU.drop 1 s else s
    signStr = if neg then "-" else ""
    withLeading = if intDigits == 0 then "0" <> body else body
    withTrailing =
      if hasDot && fracDigits == 0 then
        insertZeroAfterDot withLeading
      else
        withLeading
  in
    signStr <> withTrailing

insertZeroAfterDot :: String -> String
insertZeroAfterDot s =
  case CU.indexOf (Pattern ".") s of
    Nothing -> s
    Just idx -> CU.take (idx + 1) s <> "0" <> CU.drop (idx + 1) s

-- | Parse ISO-8601 date or timestamp (YYYY-MM-DD or YYYY-MM-DD[Tt ]H?H:MM:SS(.frac)?(Z|[+-]H?H(:?MM)?)?).
parseDateScalar :: String -> Maybe YamlDate
parseDateScalar s =
  if CU.length s < 10 then Nothing
  else case CU.charAt 4 s, CU.charAt 7 s of
    Just '-', Just '-' ->
      let
        cs = CU.toCharArray s
        len = Array.length cs
      in
        if len < 10 then Nothing
        else
          case parseFixedDigits cs 0 4, parseFixedDigits cs 5 2, parseFixedDigits cs 8 2 of
            Just year, Just month, Just day ->
              if month < 1 || month > 12 || day < 1 || day > daysInMonth year month then
                Nothing
              else if len == 10 then
                Just (YamlDate
                  { year
                  , month
                  , day
                  , hasTime: false
                  , hour: 0
                  , minute: 0
                  , second: 0
                  , fraction: ""
                  , tzOffset: Nothing
                  })
              else
                parseTimePart s cs 10 len year month day
            _, _, _ -> Nothing
    _, _ -> Nothing

parseTimePart :: String -> Array Char -> Int -> Int -> Int -> Int -> Int -> Maybe YamlDate
parseTimePart s cs idx len year month day =
  let
    sep = codeAt cs idx
  in
    if sep /= 0x54 && sep /= 0x74 && sep /= 0x20 then Nothing
    else
      let
        -- Allow multiple spaces after date if separator is space
        i0 = if sep == 0x20 then skipSpaces cs (idx + 1) len else idx + 1
        hEnd = scanDigits cs i0 len
        hDigits = hEnd - i0
      in
        if hDigits < 1 || hDigits > 2 || hEnd >= len || codeAt cs hEnd /= 0x3A then
          Nothing
        else
          let
            mStart = hEnd + 1
            sStart = mStart + 3
          in
            if sStart + 2 > len || codeAt cs (mStart + 2) /= 0x3A then
              Nothing
            else
              case parseFixedDigits cs i0 hDigits, parseFixedDigits cs mStart 2, parseFixedDigits cs sStart 2 of
                Just hour, Just minute, Just second ->
                  if hour > 23 || minute > 59 || second > 60 then
                    Nothing
                  else
                    let
                      afterSec = sStart + 2
                      fracInfo =
                        if afterSec < len && codeAt cs afterSec == 0x2E then
                          let fEnd = scanDigits cs (afterSec + 1) len
                          in if fEnd > afterSec + 1 then
                               { ok: true, frac: CU.slice (afterSec + 1) fEnd s, next: fEnd }
                             else
                               { ok: false, frac: "", next: afterSec }
                        else
                          { ok: true, frac: "", next: afterSec }
                    in
                      if not fracInfo.ok then Nothing
                      else
                        let
                          tzStart = skipSpaces cs fracInfo.next len
                        in
                          if tzStart == len then
                            if tzStart == fracInfo.next then
                              Just (YamlDate { year, month, day, hasTime: true, hour, minute, second, fraction: fracInfo.frac, tzOffset: Nothing })
                            else
                              -- Trailing spaces after time without timezone
                              Nothing
                          else
                            case parseTz cs tzStart len of
                              Nothing -> Nothing
                              Just tzOff ->
                                Just (YamlDate { year, month, day, hasTime: true, hour, minute, second, fraction: fracInfo.frac, tzOffset: Just tzOff })
                _, _, _ -> Nothing

parseTz :: Array Char -> Int -> Int -> Maybe Int
parseTz cs idx len =
  let c = codeAt cs idx
  in
    if (c == 0x5A || c == 0x7A) && idx + 1 == len then
      Just 0
    else if c == 0x2B || c == 0x2D then
      let
        sign = if c == 0x2D then -1 else 1
        hStart = idx + 1
        hEnd = scanDigits cs hStart len
        hLen = hEnd - hStart
      in
        if hLen == 1 || hLen == 2 then
          case parseFixedDigits cs hStart hLen of
            Nothing -> Nothing
            Just th ->
              if th > 23 then Nothing
              else if hEnd == len then
                Just (sign * th * 60)
              else if codeAt cs hEnd == 0x3A && hEnd + 3 == len then
                case parseFixedDigits cs (hEnd + 1) 2 of
                  Just tm | tm <= 59 -> Just (sign * (th * 60 + tm))
                  _ -> Nothing
              else
                Nothing
        else if hLen == 4 && hEnd == len then
          case parseFixedDigits cs hStart 2, parseFixedDigits cs (hStart + 2) 2 of
            Just th, Just tm | th <= 23 && tm <= 59 -> Just (sign * (th * 60 + tm))
            _, _ -> Nothing
        else
          Nothing
    else
      Nothing

isLeapYear :: Int -> Boolean
isLeapYear y = (y `mod` 4 == 0 && y `mod` 100 /= 0) || (y `mod` 400 == 0)

daysInMonth :: Int -> Int -> Int
daysInMonth y m = case m of
  1 -> 31
  2 -> if isLeapYear y then 29 else 28
  3 -> 31
  4 -> 30
  5 -> 31
  6 -> 30
  7 -> 31
  8 -> 31
  9 -> 30
  10 -> 31
  11 -> 30
  12 -> 31
  _ -> 0

parseFixedDigits :: Array Char -> Int -> Int -> Maybe Int
parseFixedDigits cs start count = tailRec go { k: 0, acc: 0 }
  where
  go { k, acc }
    | k >= count = Done (Just acc)
    | otherwise =
        let c = codeAt cs (start + k)
        in
          if c >= 0x30 && c <= 0x39 then
            Loop { k: k + 1, acc: acc * 10 + (c - 0x30) }
          else
            Done Nothing

scanDigits :: Array Char -> Int -> Int -> Int
scanDigits cs start len = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise =
        let c = codeAt cs i
        in if c >= 0x30 && c <= 0x39 then Loop (i + 1) else Done i

skipSpaces :: Array Char -> Int -> Int -> Int
skipSpaces cs start len = tailRec go start
  where
  go i
    | i >= len = Done i
    | codeAt cs i == 0x20 || codeAt cs i == 0x09 = Loop (i + 1)
    | otherwise = Done i

codeAt :: Array Char -> Int -> Int
codeAt cs i =
  if i >= 0 && i < Array.length cs then
    toCharCode (unsafePartial (Array.unsafeIndex cs i))
  else
    -1

-- | Apply an explicit YAML tag to a parsed node.
-- | `rawScalar` is `Just s` when the node was a scalar with raw text `s`.
applyTag :: SourcePos -> ParseOptions -> String -> Maybe String -> YamlValue -> Either YamlError YamlValue
applyTag pos _opts tag rawScalar val =
  case tag of
    -- Non-specific "!" forces plain scalar to YString and leaves collections as-is
    "!" ->
      case rawScalar of
        Just s -> Right (YString s)
        Nothing -> Right val

    "tag:yaml.org,2002:str" ->
      case rawScalar of
        Just s -> Right (YString s)
        Nothing -> case val of
          YNull -> Right (YString "")
          YString s -> Right (YString s)
          _ -> Left (YamlError { pos, message: "Cannot apply !!str tag to a collection" })

    "tag:yaml.org,2002:null" ->
      case rawScalar of
        Just s ->
          if isJust (parseNullScalar s) then Right YNull
          else Left (YamlError { pos, message: "Invalid !!null scalar: '" <> s <> "'" })
        Nothing -> case val of
          YNull -> Right YNull
          _ -> Left (YamlError { pos, message: "Cannot apply !!null tag to a collection" })

    "tag:yaml.org,2002:bool" ->
      case rawScalar of
        Just s -> case parseBoolScalar s of
          Just b -> Right (YBool b)
          Nothing -> Left (YamlError { pos, message: "Invalid !!bool scalar: '" <> s <> "'" })
        Nothing -> Left (YamlError { pos, message: "Cannot apply !!bool tag to a non-scalar" })

    "tag:yaml.org,2002:int" ->
      case rawScalar of
        Just s -> case parseIntScalar s of
          Just iv -> Right iv
          Nothing -> Left (YamlError { pos, message: "Invalid !!int scalar: '" <> s <> "'" })
        Nothing -> Left (YamlError { pos, message: "Cannot apply !!int tag to a non-scalar" })

    "tag:yaml.org,2002:float" ->
      case rawScalar of
        Just s -> case parseFloatScalar s of
          Just fv -> Right fv
          Nothing -> case parseIntScalar s of
            Just (YInt n) -> Right (YFloat (Int.toNumber n))
            Just (YFloat f) -> Right (YFloat f)
            _ -> Left (YamlError { pos, message: "Invalid !!float scalar: '" <> s <> "'" })
        Nothing -> Left (YamlError { pos, message: "Cannot apply !!float tag to a non-scalar" })

    "tag:yaml.org,2002:timestamp" ->
      case rawScalar of
        Just s -> case parseDateScalar s of
          Just d -> Right (YDate d)
          Nothing -> Left (YamlError { pos, message: "Invalid !!timestamp scalar: '" <> s <> "'" })
        Nothing -> Left (YamlError { pos, message: "Cannot apply !!timestamp tag to a non-scalar" })

    "tag:yaml.org,2002:seq" ->
      case val of
        YSeq _ -> Right val
        YNull -> Right (YSeq [])
        _ -> Left (YamlError { pos, message: "Expected sequence for !!seq tag" })

    "tag:yaml.org,2002:map" ->
      case val of
        YMap _ -> Right val
        YNull -> Right (YMap [])
        _ -> Left (YamlError { pos, message: "Expected mapping for !!map tag" })

    other ->
      Right (YTagged other val)
