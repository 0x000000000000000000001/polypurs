module Pandoc.Reader.Entities
  ( decodeNumericCodePoint
  , parseEntityAt
  , unescapeString
  , lookupEntity
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Data.String as String
import Partial.Unsafe (unsafePartial)
import Pandoc.Reader.Unicode
  ( fromCodes
  , isAsciiAlpha
  , isAsciiAlphaNum
  , isAsciiDigit
  , isAsciiHexDigit
  , isAsciiPunct
  , sliceCodes
  , toCodes
  )

decodeNumericCodePoint :: Int -> Int
decodeNumericCodePoint n
  | n <= 0 || n > 0x10FFFF || (n >= 0xD800 && n <= 0xDFFF) = 0xFFFD
  | otherwise = n

hexDigitVal :: Int -> Int
hexDigitVal c
  | c >= 48 && c <= 57 = c - 48
  | c >= 65 && c <= 70 = c - 55
  | otherwise = c - 87

-- | Parse an HTML5 named or numeric character reference starting at index `i` (where `codes[i] == '&'`).
-- | Returns `Just { cp1, cp2, next }` where `cp2 == 0` for single code-point entities.
parseEntityAt :: Array Int -> Int -> Int -> Maybe { cp1 :: Int, cp2 :: Int, next :: Int }
parseEntityAt codes i end
  | i >= end || unsafePartial (Array.unsafeIndex codes i) /= 38 = Nothing
  | i + 2 >= end = Nothing
  | unsafePartial (Array.unsafeIndex codes (i + 1)) == 35 = parseNumericEntity codes (i + 2) end
  | otherwise = parseNamedEntity codes (i + 1) end

parseNumericEntity :: Array Int -> Int -> Int -> Maybe { cp1 :: Int, cp2 :: Int, next :: Int }
parseNumericEntity codes start end
  | start >= end = Nothing
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes start)
      in
        if c == 120 || c == 88 then -- 'x' or 'X'
          scanHex (start + 1) 0 0
        else
          scanDec start 0 0
  where
  scanHex j acc digits
    | j >= end = Nothing
    | digits > 6 = Nothing
    | otherwise =
        let ch = unsafePartial (Array.unsafeIndex codes j)
        in
          if ch == 59 then -- ';'
            if digits >= 1 then
              Just { cp1: decodeNumericCodePoint acc, cp2: 0, next: j + 1 }
            else
              Nothing
          else if isAsciiHexDigit ch then
            let acc' = if acc > 0x110000 then acc else acc * 16 + hexDigitVal ch
            in scanHex (j + 1) acc' (digits + 1)
          else
            Nothing

  scanDec j acc digits
    | j >= end = Nothing
    | digits > 7 = Nothing
    | otherwise =
        let ch = unsafePartial (Array.unsafeIndex codes j)
        in
          if ch == 59 then -- ';'
            if digits >= 1 then
              Just { cp1: decodeNumericCodePoint acc, cp2: 0, next: j + 1 }
            else
              Nothing
          else if isAsciiDigit ch then
            let acc' = if acc > 0x110000 then acc else acc * 10 + (ch - 48)
            in scanDec (j + 1) acc' (digits + 1)
          else
            Nothing

parseNamedEntity :: Array Int -> Int -> Int -> Maybe { cp1 :: Int, cp2 :: Int, next :: Int }
parseNamedEntity codes start end
  | start >= end = Nothing
  | not (isAsciiAlpha (unsafePartial (Array.unsafeIndex codes start))) = Nothing
  | otherwise = scanName (start + 1)
  where
  maxEnd = min end (start + 32)
  scanName j
    | j >= maxEnd = Nothing
    | otherwise =
        let ch = unsafePartial (Array.unsafeIndex codes j)
        in
          if ch == 59 then -- ';'
            let name = sliceCodes codes start j
            in case lookupEntity name of
              Nothing -> Nothing
              Just cp -> Just { cp1: cp, cp2: 0, next: j + 1 }
          else if isAsciiAlphaNum ch then
            scanName (j + 1)
          else
            Nothing

patBackslash :: String.Pattern
patBackslash = String.Pattern "\\"

patAmp :: String.Pattern
patAmp = String.Pattern "&"

-- | Resolve CommonMark backslash escapes and HTML5 character references in a string
-- | (used for link destinations, link titles, and fenced code info strings).
unescapeString :: String -> String
unescapeString s =
  if not (String.contains patBackslash s || String.contains patAmp s) then s
  else
    let
      codes = toCodes s
      len = Array.length codes
    in
      ST.run do
        buf <- STArray.new
        iRef <- Ref.new 0
        ST.while (map (\i -> i < len) (Ref.read iRef)) do
          i <- Ref.read iRef
          let c = unsafePartial (Array.unsafeIndex codes i)
          if c == 92 && i + 1 < len then do
            let c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
            if isAsciiPunct c1 then do
              void (STArray.push c1 buf)
              void (Ref.write (i + 2) iRef)
            else do
              void (STArray.push c buf)
              void (Ref.write (i + 1) iRef)
          else if c == 38 then do
            case parseEntityAt codes i len of
              Just ent -> do
                void (STArray.push ent.cp1 buf)
                when (ent.cp2 /= 0) (void (STArray.push ent.cp2 buf))
                void (Ref.write ent.next iRef)
              Nothing -> do
                void (STArray.push c buf)
                void (Ref.write (i + 1) iRef)
          else do
            void (STArray.push c buf)
            void (Ref.write (i + 1) iRef)
        arr <- STArray.unsafeFreeze buf
        pure (fromCodes arr)

-- | Binary search over sorted HTML5 named entities table.
lookupEntity :: String -> Maybe Int
lookupEntity name = go 0 (Array.length entityNames - 1)
  where
  go lo hi
    | lo > hi = Nothing
    | otherwise =
        let
          mid = (lo + hi) / 2
          k = unsafePartial (Array.unsafeIndex entityNames mid)
        in
          case compare name k of
            EQ -> Just (unsafePartial (Array.unsafeIndex entityCodes mid))
            LT -> go lo (mid - 1)
            GT -> go (mid + 1) hi

-- Sorted HTML5 named entities (exact ASCII lexicographical order for binary search).
entityNames :: Array String
entityNames =
  [ "AElig"
  , "AMP"
  , "Aacute"
  , "Acirc"
  , "Agrave"
  , "Alpha"
  , "Aring"
  , "Atilde"
  , "Auml"
  , "Beta"
  , "COPY"
  , "Ccedil"
  , "Chi"
  , "Dagger"
  , "Delta"
  , "ETH"
  , "Eacute"
  , "Ecirc"
  , "Egrave"
  , "Epsilon"
  , "Eta"
  , "Euml"
  , "GT"
  , "Gamma"
  , "Iacute"
  , "Icirc"
  , "Igrave"
  , "Iota"
  , "Iuml"
  , "Kappa"
  , "LT"
  , "Lambda"
  , "Mu"
  , "Ntilde"
  , "Nu"
  , "OElig"
  , "Oacute"
  , "Ocirc"
  , "Ograve"
  , "Omega"
  , "Omicron"
  , "Oslash"
  , "Otilde"
  , "Ouml"
  , "Phi"
  , "Pi"
  , "Prime"
  , "Psi"
  , "QUOT"
  , "REG"
  , "Rho"
  , "Scaron"
  , "Sigma"
  , "THORN"
  , "TRADE"
  , "Tau"
  , "Theta"
  , "Uacute"
  , "Ucirc"
  , "Ugrave"
  , "Upsilon"
  , "Uuml"
  , "Xi"
  , "Yacute"
  , "Yuml"
  , "Zeta"
  , "aacute"
  , "acirc"
  , "acute"
  , "aelig"
  , "agrave"
  , "alefsym"
  , "alpha"
  , "amp"
  , "and"
  , "ang"
  , "apos"
  , "aring"
  , "asymp"
  , "atilde"
  , "auml"
  , "bdquo"
  , "beta"
  , "brvbar"
  , "bull"
  , "cap"
  , "ccedil"
  , "cedil"
  , "cent"
  , "chi"
  , "circ"
  , "clubs"
  , "cong"
  , "copy"
  , "crarr"
  , "cup"
  , "curren"
  , "dArr"
  , "dagger"
  , "darr"
  , "deg"
  , "delta"
  , "diams"
  , "divide"
  , "eacute"
  , "ecirc"
  , "egrave"
  , "empty"
  , "emsp"
  , "ensp"
  , "epsilon"
  , "equiv"
  , "eta"
  , "eth"
  , "euml"
  , "euro"
  , "exist"
  , "fnof"
  , "forall"
  , "frac12"
  , "frac14"
  , "frac34"
  , "frasl"
  , "gamma"
  , "ge"
  , "gt"
  , "hArr"
  , "harr"
  , "hearts"
  , "hellip"
  , "iacute"
  , "icirc"
  , "iexcl"
  , "igrave"
  , "image"
  , "infin"
  , "int"
  , "iota"
  , "iquest"
  , "isin"
  , "iuml"
  , "kappa"
  , "lArr"
  , "lambda"
  , "lang"
  , "laquo"
  , "larr"
  , "lceil"
  , "ldquo"
  , "le"
  , "lfloor"
  , "lowast"
  , "loz"
  , "lrm"
  , "lsaquo"
  , "lsquo"
  , "lt"
  , "macr"
  , "mdash"
  , "micro"
  , "middot"
  , "minus"
  , "mu"
  , "nabla"
  , "nbsp"
  , "ndash"
  , "ne"
  , "ni"
  , "not"
  , "notin"
  , "nsub"
  , "ntilde"
  , "nu"
  , "oacute"
  , "ocirc"
  , "oelig"
  , "ograve"
  , "oline"
  , "omega"
  , "omicron"
  , "oplus"
  , "or"
  , "ordf"
  , "ordm"
  , "oslash"
  , "otilde"
  , "otimes"
  , "ouml"
  , "para"
  , "part"
  , "permil"
  , "perp"
  , "phi"
  , "pi"
  , "piv"
  , "plusmn"
  , "pound"
  , "prime"
  , "prod"
  , "prop"
  , "psi"
  , "quot"
  , "rArr"
  , "radic"
  , "rang"
  , "raquo"
  , "rarr"
  , "rceil"
  , "rdquo"
  , "real"
  , "reg"
  , "rfloor"
  , "rho"
  , "rlm"
  , "rsaquo"
  , "rsquo"
  , "sbquo"
  , "scaron"
  , "sdot"
  , "sect"
  , "shy"
  , "sigma"
  , "sigmaf"
  , "sim"
  , "spades"
  , "sub"
  , "sube"
  , "sum"
  , "sup"
  , "sup1"
  , "sup2"
  , "sup3"
  , "supe"
  , "szlig"
  , "tau"
  , "there4"
  , "theta"
  , "thetasym"
  , "thinsp"
  , "thorn"
  , "tilde"
  , "times"
  , "trade"
  , "uArr"
  , "uacute"
  , "uarr"
  , "ucirc"
  , "ugrave"
  , "uml"
  , "upsih"
  , "upsilon"
  , "uuml"
  , "weierp"
  , "xi"
  , "yacute"
  , "yen"
  , "yuml"
  , "zeta"
  , "zwj"
  , "zwnj"
  ]

entityCodes :: Array Int
entityCodes =
  [ 0x00C6 -- AElig
  , 0x0026 -- AMP
  , 0x00C1 -- Aacute
  , 0x00C2 -- Acirc
  , 0x00C0 -- Agrave
  , 0x0391 -- Alpha
  , 0x00C5 -- Aring
  , 0x00C3 -- Atilde
  , 0x00C4 -- Auml
  , 0x0392 -- Beta
  , 0x00A9 -- COPY
  , 0x00C7 -- Ccedil
  , 0x03A7 -- Chi
  , 0x2021 -- Dagger
  , 0x0394 -- Delta
  , 0x00D0 -- ETH
  , 0x00C9 -- Eacute
  , 0x00CA -- Ecirc
  , 0x00C8 -- Egrave
  , 0x0395 -- Epsilon
  , 0x0397 -- Eta
  , 0x00CB -- Euml
  , 0x003E -- GT
  , 0x0393 -- Gamma
  , 0x00CD -- Iacute
  , 0x00CE -- Icirc
  , 0x00CC -- Igrave
  , 0x0399 -- Iota
  , 0x00CF -- Iuml
  , 0x039A -- Kappa
  , 0x003C -- LT
  , 0x039B -- Lambda
  , 0x039C -- Mu
  , 0x00D1 -- Ntilde
  , 0x039D -- Nu
  , 0x0152 -- OElig
  , 0x00D3 -- Oacute
  , 0x00D4 -- Ocirc
  , 0x00D2 -- Ograve
  , 0x03A9 -- Omega
  , 0x039F -- Omicron
  , 0x00D8 -- Oslash
  , 0x00D5 -- Otilde
  , 0x00D6 -- Ouml
  , 0x03A6 -- Phi
  , 0x03A0 -- Pi
  , 0x2033 -- Prime
  , 0x03A8 -- Psi
  , 0x0022 -- QUOT
  , 0x00AE -- REG
  , 0x03A1 -- Rho
  , 0x0160 -- Scaron
  , 0x03A3 -- Sigma
  , 0x00DE -- THORN
  , 0x2122 -- TRADE
  , 0x03A4 -- Tau
  , 0x0398 -- Theta
  , 0x00DA -- Uacute
  , 0x00DB -- Ucirc
  , 0x00D9 -- Ugrave
  , 0x03A5 -- Upsilon
  , 0x00DC -- Uuml
  , 0x039E -- Xi
  , 0x00DD -- Yacute
  , 0x0178 -- Yuml
  , 0x0396 -- Zeta
  , 0x00E1 -- aacute
  , 0x00E2 -- acirc
  , 0x00B4 -- acute
  , 0x00E6 -- aelig
  , 0x00E0 -- agrave
  , 0x2135 -- alefsym
  , 0x03B1 -- alpha
  , 0x0026 -- amp
  , 0x2227 -- and
  , 0x2220 -- ang
  , 0x0027 -- apos
  , 0x00E5 -- aring
  , 0x2248 -- asymp
  , 0x00E3 -- atilde
  , 0x00E4 -- auml
  , 0x201E -- bdquo
  , 0x03B2 -- beta
  , 0x00A6 -- brvbar
  , 0x2022 -- bull
  , 0x2229 -- cap
  , 0x00E7 -- ccedil
  , 0x00B8 -- cedil
  , 0x00A2 -- cent
  , 0x03C7 -- chi
  , 0x02C6 -- circ
  , 0x2663 -- clubs
  , 0x2245 -- cong
  , 0x00A9 -- copy
  , 0x21B5 -- crarr
  , 0x222A -- cup
  , 0x00A4 -- curren
  , 0x21D3 -- dArr
  , 0x2020 -- dagger
  , 0x2193 -- darr
  , 0x00B0 -- deg
  , 0x03B4 -- delta
  , 0x2666 -- diams
  , 0x00F7 -- divide
  , 0x00E9 -- eacute
  , 0x00EA -- ecirc
  , 0x00E8 -- egrave
  , 0x2205 -- empty
  , 0x2003 -- emsp
  , 0x2002 -- ensp
  , 0x03B5 -- epsilon
  , 0x2261 -- equiv
  , 0x03B7 -- eta
  , 0x00F0 -- eth
  , 0x00EB -- euml
  , 0x20AC -- euro
  , 0x2203 -- exist
  , 0x0192 -- fnof
  , 0x2200 -- forall
  , 0x00BD -- frac12
  , 0x00BC -- frac14
  , 0x00BE -- frac34
  , 0x2044 -- frasl
  , 0x03B3 -- gamma
  , 0x2265 -- ge
  , 0x003E -- gt
  , 0x21D4 -- hArr
  , 0x2194 -- harr
  , 0x2665 -- hearts
  , 0x2026 -- hellip
  , 0x00ED -- iacute
  , 0x00EE -- icirc
  , 0x00A1 -- iexcl
  , 0x00EC -- igrave
  , 0x2111 -- image
  , 0x221E -- infin
  , 0x222B -- int
  , 0x03B9 -- iota
  , 0x00BF -- iquest
  , 0x2208 -- isin
  , 0x00EF -- iuml
  , 0x03BA -- kappa
  , 0x21D0 -- lArr
  , 0x03BB -- lambda
  , 0x27E8 -- lang
  , 0x00AB -- laquo
  , 0x2190 -- larr
  , 0x2308 -- lceil
  , 0x201C -- ldquo
  , 0x2264 -- le
  , 0x230A -- lfloor
  , 0x2217 -- lowast
  , 0x25CA -- loz
  , 0x200E -- lrm
  , 0x2039 -- lsaquo
  , 0x2018 -- lsquo
  , 0x003C -- lt
  , 0x00AF -- macr
  , 0x2014 -- mdash
  , 0x00B5 -- micro
  , 0x00B7 -- middot
  , 0x2212 -- minus
  , 0x03BC -- mu
  , 0x2207 -- nabla
  , 0x00A0 -- nbsp
  , 0x2013 -- ndash
  , 0x2260 -- ne
  , 0x220B -- ni
  , 0x00AC -- not
  , 0x2209 -- notin
  , 0x2284 -- nsub
  , 0x00F1 -- ntilde
  , 0x03BD -- nu
  , 0x00F3 -- oacute
  , 0x00F4 -- ocirc
  , 0x0153 -- oelig
  , 0x00F2 -- ograve
  , 0x203E -- oline
  , 0x03C9 -- omega
  , 0x03BF -- omicron
  , 0x2295 -- oplus
  , 0x2228 -- or
  , 0x00AA -- ordf
  , 0x00BA -- ordm
  , 0x00F8 -- oslash
  , 0x00F5 -- otilde
  , 0x2297 -- otimes
  , 0x00F6 -- ouml
  , 0x00B6 -- para
  , 0x2202 -- part
  , 0x2030 -- permil
  , 0x22A5 -- perp
  , 0x03C6 -- phi
  , 0x03C0 -- pi
  , 0x03D6 -- piv
  , 0x00B1 -- plusmn
  , 0x00A3 -- pound
  , 0x2032 -- prime
  , 0x220F -- prod
  , 0x221D -- prop
  , 0x03C8 -- psi
  , 0x0022 -- quot
  , 0x21D2 -- rArr
  , 0x221A -- radic
  , 0x27E9 -- rang
  , 0x00BB -- raquo
  , 0x2192 -- rarr
  , 0x2309 -- rceil
  , 0x201D -- rdquo
  , 0x211C -- real
  , 0x00AE -- reg
  , 0x230B -- rfloor
  , 0x03C1 -- rho
  , 0x200F -- rlm
  , 0x203A -- rsaquo
  , 0x2019 -- rsquo
  , 0x201A -- sbquo
  , 0x0161 -- scaron
  , 0x22C5 -- sdot
  , 0x00A7 -- sect
  , 0x00AD -- shy
  , 0x03C3 -- sigma
  , 0x03C2 -- sigmaf
  , 0x223C -- sim
  , 0x2660 -- spades
  , 0x2282 -- sub
  , 0x2286 -- sube
  , 0x2211 -- sum
  , 0x2283 -- sup
  , 0x00B9 -- sup1
  , 0x00B2 -- sup2
  , 0x00B3 -- sup3
  , 0x2287 -- supe
  , 0x00DF -- szlig
  , 0x03C4 -- tau
  , 0x2234 -- there4
  , 0x03B8 -- theta
  , 0x03D1 -- thetasym
  , 0x2009 -- thinsp
  , 0x00FE -- thorn
  , 0x02DC -- tilde
  , 0x00D7 -- times
  , 0x2122 -- trade
  , 0x21D1 -- uArr
  , 0x00FA -- uacute
  , 0x2191 -- uarr
  , 0x00FB -- ucirc
  , 0x00F9 -- ugrave
  , 0x00A8 -- uml
  , 0x03D2 -- upsih
  , 0x03C5 -- upsilon
  , 0x00FC -- uuml
  , 0x2118 -- weierp
  , 0x03BE -- xi
  , 0x00FD -- yacute
  , 0x00A5 -- yen
  , 0x00FF -- yuml
  , 0x03B6 -- zeta
  , 0x200D -- zwj
  , 0x200C -- zwnj
  ]
