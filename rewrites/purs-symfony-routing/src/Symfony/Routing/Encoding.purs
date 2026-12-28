module Symfony.Routing.Encoding
  ( stringToCodePoints
  , codePointsToString
  , stringToUtf8Bytes
  , utf8BytesToString
  , codePointToUtf8Bytes
  , rawUrlDecode
  , rawUrlDecodeBytes
  , rawUrlEncode
  , encodePath
  , encodeQueryFragment
  , httpBuildQuery
  , hasDotSegment
  , hasDotSegmentBytes
  , hasParamDotSegment
  , encodeDotSegments
  , sanitizeLeadingDoubleSlash
  , hasForbiddenHostChar
  , isValidIpv6
  , isAsciiString
  , isValidUtf8Bytes
  , trimTrailingSlashesBytes
  , endsWithDoubleSlashBytes
  , bytesToAsciiSafePrefix
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (fromCharCode, toCharCode)
import Data.Enum (fromEnum, toEnum)
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Symfony.Routing.Types (QueryValue(..))

stringToCodePoints :: String -> Array Int
stringToCodePoints s = map fromEnum (CP.toCodePointArray s)

codePointsToString :: Array Int -> String
codePointsToString cps = CP.fromCodePointArray (Array.mapMaybe toEnum cps)

isAsciiString :: String -> Boolean
isAsciiString s = go 0
  where
  len = CU.length s
  go i
    | i >= len = true
    | otherwise = case CU.charAt i s of
        Just c -> if toCharCode c < 128 then go (i + 1) else false
        Nothing -> true

codePointToUtf8Bytes :: Int -> Array Int
codePointToUtf8Bytes cp
  | cp < 0x80 = [ cp ]
  | cp < 0x800 =
      [ 0xC0 .|. (cp `zshr` 6)
      , 0x80 .|. (cp .&. 0x3F)
      ]
  | cp < 0x10000 =
      [ 0xE0 .|. (cp `zshr` 12)
      , 0x80 .|. ((cp `zshr` 6) .&. 0x3F)
      , 0x80 .|. (cp .&. 0x3F)
      ]
  | otherwise =
      [ 0xF0 .|. (cp `zshr` 18)
      , 0x80 .|. ((cp `zshr` 12) .&. 0x3F)
      , 0x80 .|. ((cp `zshr` 6) .&. 0x3F)
      , 0x80 .|. (cp .&. 0x3F)
      ]

stringToUtf8Bytes :: String -> Array Int
stringToUtf8Bytes s =
  if isAsciiString s then
    map toCharCode (CU.toCharArray s)
  else
    ST.run do
      out <- STArray.new
      let cps = stringToCodePoints s
      let len = Array.length cps
      ST.for 0 len \i ->
        case Array.index cps i of
          Just cp ->
            if cp < 0x80 then
              void (STArray.push cp out)
            else if cp < 0x800 then do
              void (STArray.push (0xC0 .|. (cp `zshr` 6)) out)
              void (STArray.push (0x80 .|. (cp .&. 0x3F)) out)
            else if cp < 0x10000 then do
              void (STArray.push (0xE0 .|. (cp `zshr` 12)) out)
              void (STArray.push (0x80 .|. ((cp `zshr` 6) .&. 0x3F)) out)
              void (STArray.push (0x80 .|. (cp .&. 0x3F)) out)
            else do
              void (STArray.push (0xF0 .|. (cp `zshr` 18)) out)
              void (STArray.push (0x80 .|. ((cp `zshr` 12) .&. 0x3F)) out)
              void (STArray.push (0x80 .|. ((cp `zshr` 6) .&. 0x3F)) out)
              void (STArray.push (0x80 .|. (cp .&. 0x3F)) out)
          Nothing -> pure unit
      STArray.unsafeFreeze out

utf8BytesToString :: Array Int -> String
utf8BytesToString bytes =
  codePointsToString (utf8BytesToCodePoints bytes)

utf8BytesToCodePoints :: Array Int -> Array Int
utf8BytesToCodePoints bytes = ST.run do
  out <- STArray.new
  let len = Array.length bytes
  iRef <- STRef.new 0
  ST.while ((_ < len) <$> STRef.read iRef) do
    i <- STRef.read iRef
    case Array.index bytes i of
      Nothing -> void (STRef.write len iRef)
      Just b0
        | b0 < 0x80 -> do
            void (STArray.push b0 out)
            void (STRef.write (i + 1) iRef)
        | b0 >= 0xC2 && b0 <= 0xDF && i + 1 < len ->
            case Array.index bytes (i + 1) of
              Just b1 | (b1 .&. 0xC0) == 0x80 -> do
                let cp = ((b0 .&. 0x1F) `shl` 6) .|. (b1 .&. 0x3F)
                void (STArray.push cp out)
                void (STRef.write (i + 2) iRef)
              _ -> do
                void (STArray.push b0 out)
                void (STRef.write (i + 1) iRef)
        | b0 >= 0xE0 && b0 <= 0xEF && i + 2 < len ->
            case Array.index bytes (i + 1), Array.index bytes (i + 2) of
              Just b1, Just b2
                | (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 ->
                  let
                    cp = ((b0 .&. 0x0F) `shl` 12) .|. ((b1 .&. 0x3F) `shl` 6) .|. (b2 .&. 0x3F)
                  in
                    if cp >= 0x800 && (cp < 0xD800 || cp > 0xDFFF) then do
                      void (STArray.push cp out)
                      void (STRef.write (i + 3) iRef)
                    else do
                      void (STArray.push b0 out)
                      void (STRef.write (i + 1) iRef)
              _, _ -> do
                void (STArray.push b0 out)
                void (STRef.write (i + 1) iRef)
        | b0 >= 0xF0 && b0 <= 0xF4 && i + 3 < len ->
            case Array.index bytes (i + 1), Array.index bytes (i + 2), Array.index bytes (i + 3) of
              Just b1, Just b2, Just b3
                | (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 && (b3 .&. 0xC0) == 0x80 ->
                  let
                    cp = ((b0 .&. 0x07) `shl` 18) .|. ((b1 .&. 0x3F) `shl` 12) .|. ((b2 .&. 0x3F) `shl` 6) .|. (b3 .&. 0x3F)
                  in
                    if cp >= 0x10000 && cp <= 0x10FFFF then do
                      void (STArray.push cp out)
                      void (STRef.write (i + 4) iRef)
                    else do
                      void (STArray.push b0 out)
                      void (STRef.write (i + 1) iRef)
              _, _, _ -> do
                void (STArray.push b0 out)
                void (STRef.write (i + 1) iRef)
        | otherwise -> do
            void (STArray.push b0 out)
            void (STRef.write (i + 1) iRef)
  STArray.unsafeFreeze out

isValidUtf8Bytes :: Array Int -> Boolean
isValidUtf8Bytes bytes = go 0
  where
  len = Array.length bytes
  go i
    | i >= len = true
    | otherwise = case Array.index bytes i of
        Nothing -> true
        Just b0
          | b0 < 0x80 -> go (i + 1)
          | b0 >= 0xC2 && b0 <= 0xDF && i + 1 < len ->
              case Array.index bytes (i + 1) of
                Just b1 | (b1 .&. 0xC0) == 0x80 -> go (i + 2)
                _ -> false
          | b0 >= 0xE0 && b0 <= 0xEF && i + 2 < len ->
              case Array.index bytes (i + 1), Array.index bytes (i + 2) of
                Just b1, Just b2 | (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 ->
                  let cp = ((b0 .&. 0x0F) `shl` 12) .|. ((b1 .&. 0x3F) `shl` 6) .|. (b2 .&. 0x3F)
                  in if cp >= 0x800 && (cp < 0xD800 || cp > 0xDFFF) then go (i + 3) else false
                _, _ -> false
          | b0 >= 0xF0 && b0 <= 0xF4 && i + 3 < len ->
              case Array.index bytes (i + 1), Array.index bytes (i + 2), Array.index bytes (i + 3) of
                Just b1, Just b2, Just b3 | (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 && (b3 .&. 0xC0) == 0x80 ->
                  let cp = ((b0 .&. 0x07) `shl` 18) .|. ((b1 .&. 0x3F) `shl` 12) .|. ((b2 .&. 0x3F) `shl` 6) .|. (b3 .&. 0x3F)
                  in if cp >= 0x10000 && cp <= 0x10FFFF then go (i + 4) else false
                _, _, _ -> false
          | otherwise -> false

hexVal :: Int -> Int
hexVal c
  | c >= 48 && c <= 57 = c - 48
  | c >= 65 && c <= 70 = c - 55
  | c >= 97 && c <= 102 = c - 87
  | otherwise = -1

charFromCode :: Int -> Char
charFromCode n = fromMaybe ' ' (fromCharCode n)

hexUpperChar :: Int -> Char
hexUpperChar n
  | n < 10 = charFromCode (48 + n)
  | otherwise = charFromCode (55 + n)

-- | RFC 3986 rawurldecode returning exact raw decoded byte array (0..255).
rawUrlDecodeBytes :: String -> Array Int
rawUrlDecodeBytes s =
  case CU.indexOf (Pattern "%") s of
    Nothing -> stringToUtf8Bytes s
    Just _ ->
      let
        bytes = stringToUtf8Bytes s
        len = Array.length bytes
      in
        ST.run do
          out <- STArray.new
          iRef <- STRef.new 0
          ST.while ((_ < len) <$> STRef.read iRef) do
            i <- STRef.read iRef
            case Array.index bytes i of
              Nothing -> void (STRef.write len iRef)
              Just b ->
                if b == 37 && i + 2 < len then
                  case Array.index bytes (i + 1), Array.index bytes (i + 2) of
                    Just h1, Just h2 ->
                      let
                        v1 = hexVal h1
                        v2 = hexVal h2
                      in
                        if v1 >= 0 && v2 >= 0 then do
                          void (STArray.push ((v1 `shl` 4) .|. v2) out)
                          void (STRef.write (i + 3) iRef)
                        else do
                          void (STArray.push b out)
                          void (STRef.write (i + 1) iRef)
                    _, _ -> do
                      void (STArray.push b out)
                      void (STRef.write (i + 1) iRef)
                else do
                  void (STArray.push b out)
                  void (STRef.write (i + 1) iRef)
          STArray.unsafeFreeze out

-- | RFC 3986 rawurldecode (does NOT convert '+' to space).
rawUrlDecode :: String -> String
rawUrlDecode s =
  case CU.indexOf (Pattern "%") s of
    Nothing -> s
    Just _ -> utf8BytesToString (rawUrlDecodeBytes s)

isUnreservedByte :: Int -> Boolean
isUnreservedByte b =
  (b >= 65 && b <= 90)
    || (b >= 97 && b <= 122)
    || (b >= 48 && b <= 57)
    || b == 45 -- '-'
    || b == 46 -- '.'
    || b == 95 -- '_'
    || b == 126 -- '~'

isPathDecodedByte :: Int -> Boolean
isPathDecodedByte b =
  isUnreservedByte b
    || b == 47 -- '/'
    || b == 64 -- '@'
    || b == 58 -- ':'
    || b == 59 -- ';'
    || b == 44 -- ','
    || b == 61 -- '='
    || b == 43 -- '+'
    || b == 33 -- '!'
    || b == 42 -- '*'
    || b == 124 -- '|'

isQueryFragmentDecodedByte :: Int -> Boolean
isQueryFragmentDecodedByte b =
  isUnreservedByte b
    || b == 47 -- '/'
    || b == 63 -- '?'
    || b == 64 -- '@'
    || b == 58 -- ':'
    || b == 33 -- '!'
    || b == 59 -- ';'
    || b == 44 -- ','
    || b == 42 -- '*'

rawUrlEncode :: String -> String
rawUrlEncode s = encodeBytesWith isUnreservedByte false (stringToUtf8Bytes s)

-- | Exact equivalent of Symfony UrlGenerator: strtr(rawurlencode($url), $decodedChars).
-- | Preserves literal "%2F" as "%2F" (matching %252F -> %2F before %2F -> /).
encodePath :: String -> String
encodePath s =
  if allPathSafe s then s
  else encodeBytesWith isPathDecodedByte true (stringToUtf8Bytes s)
  where
  allPathSafe str = go 0
    where
    len = CU.length str
    go i
      | i >= len = true
      | otherwise = case CU.charAt i str of
          Just c ->
            let code = toCharCode c
            in if code < 128 && isPathDecodedByte code then go (i + 1) else false
          Nothing -> true

-- | Exact equivalent of Symfony strtr(rawurlencode($s), QUERY_FRAGMENT_DECODED).
encodeQueryFragment :: String -> String
encodeQueryFragment s = encodeBytesWith isQueryFragmentDecodedByte true (stringToUtf8Bytes s)

encodeBytesWith :: (Int -> Boolean) -> Boolean -> Array Int -> String
encodeBytesWith isKeep preservePct2F bytes =
  let
    len = Array.length bytes
    chars = ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      ST.while ((_ < len) <$> STRef.read iRef) do
        i <- STRef.read iRef
        case Array.index bytes i of
          Nothing -> void (STRef.write len iRef)
          Just b ->
            if preservePct2F && b == 37 && i + 2 < len
              && Array.index bytes (i + 1) == Just 50 -- '2'
              && Array.index bytes (i + 2) == Just 70 -- 'F'
            then do
              void (STArray.push (charFromCode 37) out)
              void (STArray.push (charFromCode 50) out)
              void (STArray.push (charFromCode 70) out)
              void (STRef.write (i + 3) iRef)
            else if isKeep b then do
              void (STArray.push (charFromCode b) out)
              void (STRef.write (i + 1) iRef)
            else do
              void (STArray.push (charFromCode 37) out)
              void (STArray.push (hexUpperChar ((b `zshr` 4) .&. 0x0F)) out)
              void (STArray.push (hexUpperChar (b .&. 0x0F)) out)
              void (STRef.write (i + 1) iRef)
      STArray.unsafeFreeze out
  in
    CU.fromCharArray chars

-- | Exact equivalent of Symfony:
-- | strtr(http_build_query($extra, '', '&', PHP_QUERY_RFC3986), QUERY_FRAGMENT_DECODED)
httpBuildQuery :: Array (Tuple String QueryValue) -> String
httpBuildQuery entries =
  let
    parts = ST.run do
      out <- STArray.new
      let
        emitPair rawKey qval = case qval of
          QNull -> pure unit
          QScalar s -> do
            let encKey = encodeQueryFragment rawKey
            let encVal = encodeQueryFragment s
            void (STArray.push (encKey <> "=" <> encVal) out)
          QList items -> do
            let n = Array.length items
            ST.for 0 n \idx ->
              case Array.index items idx of
                Just item -> emitPair (rawKey <> "[" <> show idx <> "]") item
                Nothing -> pure unit
            pure unit
          QMap kvs -> do
            let n = Array.length kvs
            ST.for 0 n \idx ->
              case Array.index kvs idx of
                Just (Tuple subKey subVal) -> emitPair (rawKey <> "[" <> subKey <> "]") subVal
                Nothing -> pure unit
            pure unit
      let total = Array.length entries
      ST.for 0 total \i ->
        case Array.index entries i of
          Just (Tuple k v) -> emitPair k v
          Nothing -> pure unit
      STArray.unsafeFreeze out
  in
    joinAmp parts
  where
  joinAmp arr = go 0 ""
    where
    len = Array.length arr
    go i acc
      | i >= len = acc
      | otherwise = case Array.index arr i of
          Just s -> go (i + 1) (if i == 0 then s else acc <> "&" <> s)
          Nothing -> acc

-- | Matches Symfony: str_contains($p, '/.') && preg_match('#/\.\.?(?:/|$)#D', $p)
hasDotSegment :: String -> Boolean
hasDotSegment s =
  case CU.indexOf (Pattern "/.") s of
    Nothing -> false
    Just firstIdx -> scan firstIdx
  where
  len = CU.length s
  isSlashAt idx = case CU.charAt idx s of
    Just c -> toCharCode c == 47
    Nothing -> false
  isDotAt idx = case CU.charAt idx s of
    Just c -> toCharCode c == 46
    Nothing -> false
  scan i
    | i + 1 >= len = false
    | isSlashAt i && isDotAt (i + 1) =
        let after1 = i + 2
        in
          if after1 == len || isSlashAt after1 then true
          else if isDotAt after1 && (after1 + 1 == len || isSlashAt (after1 + 1)) then true
          else scan (i + 1)
    | otherwise = scan (i + 1)

-- | Matches Symfony UrlGenerator: preg_match('#(?:^|/)\.\.?(?:/|$)#D', $s)
hasParamDotSegment :: String -> Boolean
hasParamDotSegment s =
  let
    len = CU.length s
    isSlashAt idx = case CU.charAt idx s of
      Just c -> toCharCode c == 47
      Nothing -> false
    isDotAt idx = case CU.charAt idx s of
      Just c -> toCharCode c == 46
      Nothing -> false
    checkAtStart idx =
      isDotAt idx &&
        ( idx + 1 == len
            || isSlashAt (idx + 1)
            || (isDotAt (idx + 1) && (idx + 2 == len || isSlashAt (idx + 2)))
        )
    scan i
      | i >= len = false
      | i == 0 && checkAtStart 0 = true
      | isSlashAt i && i + 1 < len && checkAtStart (i + 1) = true
      | otherwise = scan (i + 1)
  in
    scan 0

-- | Encodes "." -> "%2E" and ".." -> "%2E%2E" path segments (RFC 3986 section 3.3).
encodeDotSegments :: String -> String
encodeDotSegments s =
  case CU.indexOf (Pattern "/.") s of
    Nothing -> s
    Just _ ->
      let
        segs = splitOnSlash s
        encoded = map
          (\seg ->
            if seg == "." then "%2E"
            else if seg == ".." then "%2E%2E"
            else seg
          )
          segs
      in
        joinSlash encoded

-- | Byte-level dot-segment check (identical to Symfony on raw decoded byte strings).
hasDotSegmentBytes :: Array Int -> Boolean
hasDotSegmentBytes bytes = scan 0
  where
  len = Array.length bytes
  isByte idx b = Array.index bytes idx == Just b
  scan i
    | i + 1 >= len = false
    | isByte i 47 && isByte (i + 1) 46 =
        let after1 = i + 2
        in
          if after1 == len || isByte after1 47 then true
          else if isByte after1 46 && (after1 + 1 == len || isByte (after1 + 1) 47) then true
          else scan (i + 1)
    | otherwise = scan (i + 1)

trimTrailingSlashesBytes :: Array Int -> Array Int
trimTrailingSlashesBytes bytes =
  let
    len = Array.length bytes
    end = scan len
  in
    if end == len then bytes
    else Array.slice 0 end bytes
  where
  scan i
    | i <= 0 = 0
    | Array.index bytes (i - 1) == Just 47 = scan (i - 1)
    | otherwise = i

endsWithDoubleSlashBytes :: Array Int -> Boolean
endsWithDoubleSlashBytes bytes =
  let len = Array.length bytes
  in len >= 2 && Array.index bytes (len - 1) == Just 47 && Array.index bytes (len - 2) == Just 47

-- | Converts raw bytes to a radix lookup prefix string where non-ASCII bytes become
-- | U+FFFD so ASCII prefixes traverse normally while UTF-8 prefixes never falsely match.
bytesToAsciiSafePrefix :: Array Int -> String
bytesToAsciiSafePrefix bytes =
  let
    len = Array.length bytes
    chars = ST.run do
      out <- STArray.new
      ST.for 0 len \i ->
        case Array.index bytes i of
          Just b ->
            if b < 128 then void (STArray.push (charFromCode b) out)
            else void (STArray.push (charFromCode 0xFFFD) out)
          Nothing -> pure unit
      STArray.unsafeFreeze out
  in
    CU.fromCharArray chars

splitOnSlash :: String -> Array String
splitOnSlash s = ST.run do
  out <- STArray.new
  let len = CU.length s
  startRef <- STRef.new 0
  ST.for 0 len \i ->
    case CU.charAt i s of
      Just c | toCharCode c == 47 -> do
        st <- STRef.read startRef
        void (STArray.push (CU.slice st i s) out)
        void (STRef.write (i + 1) startRef)
      _ -> pure unit
  stFinal <- STRef.read startRef
  void (STArray.push (CU.slice stFinal len s) out)
  STArray.unsafeFreeze out

joinSlash :: Array String -> String
joinSlash arr = go 0 ""
  where
  len = Array.length arr
  go i acc
    | i >= len = acc
    | otherwise = case Array.index arr i of
        Just s -> go (i + 1) (if i == 0 then s else acc <> "/" <> s)
        Nothing -> acc

-- | Matches Symfony redirect sanitizer:
-- | preg_replace(['#^/[\t\n\r]*+\K/#', '#^/[\t\n\r]*+\K\\\\#'], ['%2F', '%5C'], $pathinfo)
sanitizeLeadingDoubleSlash :: String -> String
sanitizeLeadingDoubleSlash s =
  let len = CU.length s
  in
    if len < 2 then s
    else case CU.charAt 0 s of
      Just c0 | toCharCode c0 == 47 ->
        let
          idx = skipTabNlCr 1 len
        in
          case CU.charAt idx s of
            Just c ->
              let code = toCharCode c
              in
                if code == 47 then
                  CU.slice 0 idx s <> "%2F" <> CU.slice (idx + 1) len s
                else if code == 92 then
                  CU.slice 0 idx s <> "%5C" <> CU.slice (idx + 1) len s
                else s
            Nothing -> s
      _ -> s
  where
  skipTabNlCr i n
    | i >= n = n
    | otherwise = case CU.charAt i s of
        Just c ->
          let code = toCharCode c
          in if code == 9 || code == 10 || code == 13 then skipTabNlCr (i + 1) n else i
        Nothing -> n

-- | Matches Symfony UrlGenerator forbidden host character check (including IDNA dots
-- | U+3002, U+FF0E, U+FF61, while permitting valid bracketed IPv6 literals like "[::1]").
hasForbiddenHostChar :: String -> Boolean
hasForbiddenHostChar val =
  let
    cps = stringToCodePoints val
    len = Array.length cps
    hasBad = go 0
      where
      go i
        | i >= len = false
        | otherwise = case Array.index cps i of
            Just cp ->
              if isForbiddenHostCp cp then true
              else go (i + 1)
            Nothing -> false
  in
    if not hasBad then false
    else not (isBracketedIpv6 val)
  where
  isForbiddenHostCp cp =
    (cp >= 0x00 && cp <= 0x20)
      || cp == 0x23 -- '#'
      || cp == 0x25 -- '%'
      || cp == 0x2F -- '/'
      || cp == 0x3A -- ':'
      || cp == 0x3C -- '<'
      || cp == 0x3E -- '>'
      || cp == 0x3F -- '?'
      || cp == 0x40 -- '@'
      || cp == 0x5B -- '['
      || cp == 0x5C -- '\\'
      || cp == 0x5D -- ']'
      || cp == 0x5E -- '^'
      || cp == 0x7C -- '|'
      || cp == 0x7F
      || cp == 0x3002
      || cp == 0xFF0E
      || cp == 0xFF61

isBracketedIpv6 :: String -> Boolean
isBracketedIpv6 s =
  let len = CU.length s
  in
    if len < 4 then false
    else case CU.charAt 0 s, CU.charAt (len - 1) s of
      Just c0, Just c1 | toCharCode c0 == 91 && toCharCode c1 == 93 ->
        isValidIpv6 (CU.slice 1 (len - 1) s)
      _, _ -> false

-- | Pure RFC 4291 IPv6 address validator (supports :: compression and embedded IPv4).
isValidIpv6 :: String -> Boolean
isValidIpv6 s =
  let len = CU.length s
  in
    if len < 2 then false
    else
      case CU.indexOf (Pattern "::") s of
        Just dblIdx ->
          let
            left = CU.slice 0 dblIdx s
            right = CU.slice (dblIdx + 2) len s
          in
            case CU.indexOf (Pattern "::") right of
              Just _ -> false -- at most one "::"
              Nothing ->
                let
                  lGroups = if left == "" then Just 0 else countIpv6Side left false
                  rGroups = if right == "" then Just 0 else countIpv6Side right true
                in
                  case lGroups, rGroups of
                    Just lg, Just rg -> lg + rg <= 7
                    _, _ -> false
        Nothing ->
          case countIpv6Side s true of
            Just g -> g == 8
            Nothing -> false

countIpv6Side :: String -> Boolean -> Maybe Int
countIpv6Side side allowIpv4 =
  let
    parts = splitOnColon side
    n = Array.length parts
  in
    go 0 0 parts n
  where
  go i acc parts n
    | i >= n = Just acc
    | otherwise = case Array.index parts i of
        Nothing -> Nothing
        Just part ->
          if i == n - 1 && allowIpv4 && isJustDot part then
            if isValidIpv4 part then Just (acc + 2) else Nothing
          else if isValidHextet part then
            go (i + 1) (acc + 1) parts n
          else Nothing
  isJustDot p = case CU.indexOf (Pattern ".") p of
    Just _ -> true
    Nothing -> false

isValidHextet :: String -> Boolean
isValidHextet p =
  let len = CU.length p
  in
    len >= 1 && len <= 4 && allHex 0 len
  where
  allHex i n
    | i >= n = true
    | otherwise = case CU.charAt i p of
        Just c -> if hexVal (toCharCode c) >= 0 then allHex (i + 1) n else false
        Nothing -> false

isValidIpv4 :: String -> Boolean
isValidIpv4 s =
  let parts = splitOnDot s
  in
    Array.length parts == 4 && Array.all isOctet parts
  where
  isOctet p =
    let len = CU.length p
    in
      if len < 1 || len > 3 then false
      else if len > 1 && CU.charAt 0 p == Just (charFromCode 48) then false
      else case parseDec 0 0 len p of
        Just v -> v >= 0 && v <= 255
        Nothing -> false
  parseDec i acc n str
    | i >= n = Just acc
    | otherwise = case CU.charAt i str of
        Just c ->
          let d = toCharCode c - 48
          in if d >= 0 && d <= 9 then parseDec (i + 1) (acc * 10 + d) n str else Nothing
        Nothing -> Nothing

splitOnColon :: String -> Array String
splitOnColon s = ST.run do
  out <- STArray.new
  let len = CU.length s
  startRef <- STRef.new 0
  ST.for 0 len \i ->
    case CU.charAt i s of
      Just c | toCharCode c == 58 -> do
        st <- STRef.read startRef
        void (STArray.push (CU.slice st i s) out)
        void (STRef.write (i + 1) startRef)
      _ -> pure unit
  stFinal <- STRef.read startRef
  void (STArray.push (CU.slice stFinal len s) out)
  STArray.unsafeFreeze out

splitOnDot :: String -> Array String
splitOnDot s = ST.run do
  out <- STArray.new
  let len = CU.length s
  startRef <- STRef.new 0
  ST.for 0 len \i ->
    case CU.charAt i s of
      Just c | toCharCode c == 46 -> do
        st <- STRef.read startRef
        void (STArray.push (CU.slice st i s) out)
        void (STRef.write (i + 1) startRef)
      _ -> pure unit
  stFinal <- STRef.read startRef
  void (STArray.push (CU.slice stFinal len s) out)
  STArray.unsafeFreeze out
