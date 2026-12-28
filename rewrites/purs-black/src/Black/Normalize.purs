module Black.Normalize
  ( normalizeStringLiteral
  , normalizeDocstring
  , normalizeNumericLiteral
  , normalizeComment
  , isFStringLiteral
  , hasUnderscoreInNumber
  , spacesOf
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.String as String
import Data.String.CodeUnits as CU
import Partial.Unsafe (unsafePartial)

-- | Cached indentation strings for fast O(1) lookup.
spacesOf :: Int -> String
spacesOf n
  | n <= 0 = ""
  | n == 1 = "    "
  | n == 2 = "        "
  | n == 3 = "            "
  | n == 4 = "                "
  | n == 5 = "                    "
  | n == 6 = "                        "
  | n == 7 = "                            "
  | n == 8 = "                                "
  | otherwise = repeatSpaces (n * 4)

repeatSpaces :: Int -> String
repeatSpaces count =
  ST.run do
    arr <- STArray.new
    ST.for 0 count \_ -> void (STArray.push " " arr)
    parts <- STArray.unsafeFreeze arr
    pure (String.joinWith "" parts)

-- | Check if a raw Python string token has an f/F prefix.
isFStringLiteral :: String -> Boolean
isFStringLiteral raw =
  let
    cs = CU.toCharArray raw
    len = Array.length cs
  in
    go cs len 0
  where
  go cs len i
    | i >= len = false
    | otherwise =
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        in
          if c == 0x22 || c == 0x27 then false
          else if c == 0x66 || c == 0x46 then true
          else go cs len (i + 1)

-- | Check if a raw numeric literal contains an underscore separator (Python 3.6+).
hasUnderscoreInNumber :: String -> Boolean
hasUnderscoreInNumber raw =
  let
    cs = CU.toCharArray raw
    len = Array.length cs
  in
    go cs len 0
  where
  go cs len i
    | i >= len = false
    | otherwise =
        if toCharCode (unsafePartial (Array.unsafeIndex cs i)) == 0x5F then true
        else go cs len (i + 1)

-- | Normalize a Python comment line/inline comment per Black 25.11.0.
normalizeComment :: String -> String
normalizeComment raw =
  let
    cs = CU.toCharArray raw
    len = Array.length cs
    end = trimRightEnd cs len
  in
    if end <= 1 then "#"
    else
      let c1 = toCharCode (unsafePartial (Array.unsafeIndex cs 1))
      in
        if c1 == 0x20 || c1 == 0x23 || c1 == 0x21 || c1 == 0x27 || c1 == 0x3A then
          if end == len then raw else CU.slice 0 end raw
        else
          "# " <> CU.slice 1 end raw

trimRightEnd :: Array Char -> Int -> Int
trimRightEnd cs i
  | i <= 0 = 0
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs (i - 1)))
      in if c == 0x20 || c == 0x09 || c == 0x0D then trimRightEnd cs (i - 1) else i

-- | Normalize a Python numeric literal per Black 25.11.0.
normalizeNumericLiteral :: String -> String
normalizeNumericLiteral raw =
  let
    cs = CU.toCharArray raw
    len = Array.length cs
  in
    if len == 0 then raw
    else
      let c0 = toCharCode (unsafePartial (Array.unsafeIndex cs 0))
      in
        if len >= 2 && c0 == 0x30 then
          let c1 = toCharCode (unsafePartial (Array.unsafeIndex cs 1))
          in
            if c1 == 0x78 || c1 == 0x58 then normalizeHex raw cs len
            else if c1 == 0x62 || c1 == 0x42 then
              if c1 == 0x62 then raw else "0b" <> CU.slice 2 len raw
            else if c1 == 0x6F || c1 == 0x4F then
              if c1 == 0x6F then raw else "0o" <> CU.slice 2 len raw
            else normalizeDecimal raw cs len
        else normalizeDecimal raw cs len

normalizeHex :: String -> Array Char -> Int -> String
normalizeHex raw cs len =
  let
    needsChange =
      toCharCode (unsafePartial (Array.unsafeIndex cs 1)) == 0x58
        || hasLowerHex cs 2 len
  in
    if not needsChange then raw
    else
      ST.run do
        out <- STArray.new
        _ <- STArray.push "0x" out
        rsRef <- STRef.new 2
        ST.for 2 len \i -> do
          let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
          when (c >= 0x61 && c <= 0x66) do
            rs <- STRef.read rsRef
            when (i > rs) (void (STArray.push (CU.slice rs i raw) out))
            _ <- STArray.push (hexUpper c) out
            _ <- STRef.write (i + 1) rsRef
            pure unit
        rs <- STRef.read rsRef
        when (len > rs) (void (STArray.push (CU.slice rs len raw) out))
        parts <- STArray.unsafeFreeze out
        pure (String.joinWith "" parts)

hasLowerHex :: Array Char -> Int -> Int -> Boolean
hasLowerHex cs i len
  | i >= len = false
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
      in if c >= 0x61 && c <= 0x66 then true else hasLowerHex cs (i + 1) len

hexUpper :: Int -> String
hexUpper c = case c of
  0x61 -> "A"
  0x62 -> "B"
  0x63 -> "C"
  0x64 -> "D"
  0x65 -> "E"
  _ -> "F"

isPlainDecimalInt :: Array Char -> Int -> Int -> Boolean
isPlainDecimalInt cs i len
  | i >= len = true
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
      in
        if c == 0x2E || c == 0x45 || c == 0x65 || c == 0x4A then false
        else isPlainDecimalInt cs (i + 1) len

normalizeDecimal :: String -> Array Char -> Int -> String
normalizeDecimal raw cs len =
  if isPlainDecimalInt cs 0 len then raw
  else
    ST.run do
      out <- STArray.new
      let c0 = toCharCode (unsafePartial (Array.unsafeIndex cs 0))
      when (c0 == 0x2E) (void (STArray.push "0" out))
      rsRef <- STRef.new 0
      iRef <- STRef.new 0
      ST.while (map (_ < len) (STRef.read iRef)) do
        i <- STRef.read iRef
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        if c == 0x2E then do
          let
            needsZero =
              if i + 1 >= len then true
              else
                let nc = toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1)))
                in nc == 0x65 || nc == 0x45 || nc == 0x6A || nc == 0x4A
          when needsZero do
            rs <- STRef.read rsRef
            _ <- STArray.push (CU.slice rs (i + 1) raw) out
            _ <- STArray.push "0" out
            _ <- STRef.write (i + 1) rsRef
            pure unit
          _ <- STRef.write (i + 1) iRef
          pure unit
        else if c == 0x45 || c == 0x65 then do
          let
            hasPlus =
              i + 1 < len && toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1))) == 0x2B
          if c == 0x45 || hasPlus then do
            rs <- STRef.read rsRef
            when (i > rs) (void (STArray.push (CU.slice rs i raw) out))
            _ <- STArray.push "e" out
            let nextI = if hasPlus then i + 2 else i + 1
            _ <- STRef.write nextI rsRef
            _ <- STRef.write nextI iRef
            pure unit
          else do
            _ <- STRef.write (i + 1) iRef
            pure unit
        else if c == 0x4A then do
          rs <- STRef.read rsRef
          when (i > rs) (void (STArray.push (CU.slice rs i raw) out))
          _ <- STArray.push "j" out
          _ <- STRef.write (i + 1) rsRef
          _ <- STRef.write (i + 1) iRef
          pure unit
        else do
          _ <- STRef.write (i + 1) iRef
          pure unit
      rs <- STRef.read rsRef
      when (len > rs) (void (STArray.push (if rs == 0 then raw else CU.slice rs len raw) out))
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

-- | Normalize Python string prefix and quotes per Black 25.11.0.
normalizeStringLiteral :: String -> String
normalizeStringLiteral raw =
  let
    cs = CU.toCharArray raw
    len = Array.length cs
    qStart = findQuoteStart cs len 0
  in
    if qStart >= len then raw
    else
      let
        qCode = toCharCode (unsafePartial (Array.unsafeIndex cs qStart))
        isTriple =
          qStart + 5 <= len
            && toCharCode (unsafePartial (Array.unsafeIndex cs (qStart + 1))) == qCode
            && toCharCode (unsafePartial (Array.unsafeIndex cs (qStart + 2))) == qCode
        qLen = if isTriple then 3 else 1
        bodyStart = qStart + qLen
        bodyEnd = len - qLen
      in
        if bodyEnd < bodyStart then raw
        else if qStart == 0 && not isTriple then
          -- Fast path for the 95% common case: unprefixed single-line string literal
          normalizeRegularString raw cs false "" qCode bodyStart bodyEnd
        else
          let
            pf = parsePrefixBits cs qStart
            rCode = pf `mod` 256
            isRaw = rCode /= 0
            isF = ((pf / 256) `mod` 2) /= 0
            hasB = ((pf / 512) `mod` 2) /= 0
            normPrefix =
              (if rCode == 0x52 then "R" else if rCode == 0x72 then "r" else "")
                <> (if isF then "f" else "")
                <> (if hasB then "b" else "")
            prefixChanged =
              CU.length normPrefix /= qStart
                || not (prefixMatches cs qStart (CU.toCharArray normPrefix) 0)
          in
            if isTriple then
              normalizeTriple raw cs prefixChanged normPrefix qCode bodyStart bodyEnd
            else if isF then
              normalizeFString raw cs prefixChanged normPrefix qCode bodyStart bodyEnd
            else if isRaw then
              normalizeRawString raw cs prefixChanged normPrefix qCode bodyStart bodyEnd
            else
              normalizeRegularString raw cs prefixChanged normPrefix qCode bodyStart bodyEnd

findQuoteStart :: Array Char -> Int -> Int -> Int
findQuoteStart cs len i
  | i >= len = len
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
      in if c == 0x22 || c == 0x27 then i else findQuoteStart cs len (i + 1)

-- | Pack (rChar, hasF, hasB) into an unboxed Int (zero heap/slab allocation).
parsePrefixBits :: Array Char -> Int -> Int
parsePrefixBits cs qStart = go 0 0 0 0
  where
  go i rChar fBit bBit
    | i >= qStart = rChar + fBit * 256 + bBit * 512
    | otherwise =
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        in
          if c == 0x72 || c == 0x52 then go (i + 1) c fBit bBit
          else if c == 0x66 || c == 0x46 then go (i + 1) rChar 1 bBit
          else if c == 0x62 || c == 0x42 then go (i + 1) rChar fBit 1
          else go (i + 1) rChar fBit bBit

prefixMatches :: Array Char -> Int -> Array Char -> Int -> Boolean
prefixMatches cs qStart ncs i
  | i >= qStart = true
  | otherwise =
      if unsafePartial (Array.unsafeIndex cs i) == unsafePartial (Array.unsafeIndex ncs i) then
        prefixMatches cs qStart ncs (i + 1)
      else false

normalizeTriple :: String -> Array Char -> Boolean -> String -> Int -> Int -> Int -> String
normalizeTriple raw cs prefixChanged prefix qCode bodyStart bodyEnd =
  if qCode == 0x22 then
    if prefixChanged then prefix <> "\"\"\"" <> CU.slice bodyStart bodyEnd raw <> "\"\"\""
    else raw
  else
    let
      endsWithDq =
        bodyEnd > bodyStart && toCharCode (unsafePartial (Array.unsafeIndex cs (bodyEnd - 1))) == 0x22
      hasTripleDq = containsTripleDq cs bodyStart bodyEnd
    in
      if endsWithDq || hasTripleDq then
        if prefixChanged then prefix <> "'''" <> CU.slice bodyStart bodyEnd raw <> "'''"
        else raw
      else
        prefix <> "\"\"\"" <> CU.slice bodyStart bodyEnd raw <> "\"\"\""

containsTripleDq :: Array Char -> Int -> Int -> Boolean
containsTripleDq cs i end
  | i + 2 >= end = false
  | otherwise =
      if toCharCode (unsafePartial (Array.unsafeIndex cs i)) == 0x22
        && toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1))) == 0x22
        && toCharCode (unsafePartial (Array.unsafeIndex cs (i + 2))) == 0x22
      then true
      else containsTripleDq cs (i + 1) end

normalizeFString :: String -> Array Char -> Boolean -> String -> Int -> Int -> Int -> String
normalizeFString raw cs prefixChanged prefix qCode bodyStart bodyEnd =
  if qCode == 0x22 then
    if prefixChanged then prefix <> "\"" <> CU.slice bodyStart bodyEnd raw <> "\""
    else raw
  else
    let hasDq = containsChar cs 0x22 bodyStart bodyEnd
    in
      if hasDq then
        if prefixChanged then prefix <> "'" <> CU.slice bodyStart bodyEnd raw <> "'"
        else raw
      else
        prefix <> "\"" <> CU.slice bodyStart bodyEnd raw <> "\""

containsChar :: Array Char -> Int -> Int -> Int -> Boolean
containsChar cs target i end
  | i >= end = false
  | otherwise =
      if toCharCode (unsafePartial (Array.unsafeIndex cs i)) == target then true
      else containsChar cs target (i + 1) end

normalizeRawString :: String -> Array Char -> Boolean -> String -> Int -> Int -> Int -> String
normalizeRawString raw cs prefixChanged prefix qCode bodyStart bodyEnd =
  if qCode == 0x22 then
    if prefixChanged then prefix <> "\"" <> CU.slice bodyStart bodyEnd raw <> "\""
    else raw
  else
    let hasUnescapedDq = hasUnescapedChar cs 0x22 bodyStart end 0
    in
      if hasUnescapedDq then
        if prefixChanged then prefix <> "'" <> CU.slice bodyStart bodyEnd raw <> "'"
        else raw
      else
        prefix <> "\"" <> CU.slice bodyStart bodyEnd raw <> "\""
  where
  end = bodyEnd

hasUnescapedChar :: Array Char -> Int -> Int -> Int -> Int -> Boolean
hasUnescapedChar cs target i end bsCount
  | i >= end = false
  | otherwise =
      let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
      in
        if c == 0x5C then hasUnescapedChar cs target (i + 1) end (bsCount + 1)
        else if c == target && (bsCount `mod` 2 == 0) then true
        else hasUnescapedChar cs target (i + 1) end 0

normalizeRegularString :: String -> Array Char -> Boolean -> String -> Int -> Int -> Int -> String
normalizeRegularString raw cs prefixChanged prefix qCode bodyStart bodyEnd =
  let
    -- Fast unboxed Int scan: returns packed (dq, sq, hasRedundant, hadEsc) with zero ADT allocation.
    bits = scanQuoteCountsBits cs qCode bodyStart bodyEnd
    hasAnyEsc = (bits `mod` 2) /= 0
    hasRedundant = ((bits / 2) `mod` 2) /= 0
    sq = (bits / 4) `mod` 16384
    dq = bits / 65536
    chosen = if sq < dq then 0x27 else 0x22
  in
    if chosen == qCode && not hasRedundant && not prefixChanged then
      raw
    else
      let qStr = if chosen == 0x22 then "\"" else "'"
      in
        if not hasAnyEsc && not hasRedundant && dq == 0 && sq == 0 then
          prefix <> qStr <> CU.slice bodyStart bodyEnd raw <> qStr
        else
          prefix <> qStr <> rewriteStringBody raw cs bodyStart bodyEnd chosen <> qStr

scanQuoteCountsBits :: Array Char -> Int -> Int -> Int -> Int
scanQuoteCountsBits cs origQ start end = go start 0 0 0 0
  where
  otherQ = if origQ == 0x22 then 0x27 else 0x22
  go i dq sq red hadEsc
    | i >= end = dq * 65536 + sq * 4 + red * 2 + hadEsc
    | otherwise =
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        in
          if c == 0x5C && i + 1 < end then
            let nc = toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1)))
            in
              if nc == 0x22 then
                go (i + 2) (min 16383 (dq + 1)) sq (if nc == otherQ then 1 else red) 1
              else if nc == 0x27 then
                go (i + 2) dq (min 16383 (sq + 1)) (if nc == otherQ then 1 else red) 1
              else
                go (i + 2) dq sq red hadEsc
          else if c == 0x22 then
            go (i + 1) (min 16383 (dq + 1)) sq red hadEsc
          else if c == 0x27 then
            go (i + 1) dq (min 16383 (sq + 1)) red hadEsc
          else
            go (i + 1) dq sq red hadEsc

rewriteStringBody :: String -> Array Char -> Int -> Int -> Int -> String
rewriteStringBody raw cs start end targetQ =
  let
    otherQ = if targetQ == 0x22 then 0x27 else 0x22
    escTarget = if targetQ == 0x22 then "\\\"" else "\\'"
    otherStr = if otherQ == 0x22 then "\"" else "'"
  in
    ST.run do
      out <- STArray.new
      rsRef <- STRef.new start
      iRef <- STRef.new start
      ST.while (map (_ < end) (STRef.read iRef)) do
        i <- STRef.read iRef
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        if c == 0x5C && i + 1 < end then do
          let nc = toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1)))
          if nc == otherQ then do
            rs <- STRef.read rsRef
            when (i > rs) (void (STArray.push (CU.slice rs i raw) out))
            _ <- STArray.push otherStr out
            _ <- STRef.write (i + 2) rsRef
            _ <- STRef.write (i + 2) iRef
            pure unit
          else do
            _ <- STRef.write (i + 2) iRef
            pure unit
        else if c == targetQ then do
          rs <- STRef.read rsRef
          when (i > rs) (void (STArray.push (CU.slice rs i raw) out))
          _ <- STArray.push escTarget out
          _ <- STRef.write (i + 1) rsRef
          _ <- STRef.write (i + 1) iRef
          pure unit
        else do
          _ <- STRef.write (i + 1) iRef
          pure unit
      rs <- STRef.read rsRef
      when (end > rs) (void (STArray.push (CU.slice rs end raw) out))
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

-- | Normalize a docstring's quotes and multi-line indentation per Black 25.11.0.
normalizeDocstring :: Int -> String -> String
normalizeDocstring depth raw =
  let
    norm = normalizeStringLiteral raw
    cs = CU.toCharArray norm
    len = Array.length cs
  in
    if not (containsChar cs 0x0A 0 len) then norm
    else
      let
        lines = String.split (String.Pattern "\n") norm
        nLines = Array.length lines
      in
        if nLines <= 1 then norm
        else
          let
            indent = spacesOf depth
            minIndent = computeMinDocIndent lines nLines 1 1000000
          in
            ST.run do
              out <- STArray.new
              let line0 = stripTrailingSpaces (unsafePartial (Array.unsafeIndex lines 0))
              _ <- STArray.push line0 out
              ST.for 1 nLines \i -> do
                let rawLine = stripTrailingSpaces (unsafePartial (Array.unsafeIndex lines i))
                let isLast = i == nLines - 1
                _ <- STArray.push "\n" out
                if CU.length rawLine == 0 then
                  pure unit
                else if isLast && isOnlyClosingQuotes rawLine then do
                  _ <- STArray.push indent out
                  _ <- STArray.push (stripLeadingSpaces rawLine) out
                  pure unit
                else do
                  let lead = countLeadingSpaces rawLine
                  let dropN = min lead minIndent
                  _ <- STArray.push indent out
                  _ <- STArray.push (CU.drop dropN rawLine) out
                  pure unit
              parts <- STArray.unsafeFreeze out
              pure (String.joinWith "" parts)

computeMinDocIndent :: Array String -> Int -> Int -> Int -> Int
computeMinDocIndent lines nLines i best
  | i >= nLines = if best == 1000000 then 0 else best
  | otherwise =
      let
        line = stripTrailingSpaces (unsafePartial (Array.unsafeIndex lines i))
        isLast = i == nLines - 1
      in
        if CU.length line == 0 || (isLast && isOnlyClosingQuotes line) then
          computeMinDocIndent lines nLines (i + 1) best
        else
          computeMinDocIndent lines nLines (i + 1) (min best (countLeadingSpaces line))

countLeadingSpaces :: String -> Int
countLeadingSpaces s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    go cs len 0
  where
  go cs len i
    | i >= len = i
    | otherwise =
        if toCharCode (unsafePartial (Array.unsafeIndex cs i)) == 0x20 then go cs len (i + 1)
        else i

stripLeadingSpaces :: String -> String
stripLeadingSpaces s = CU.drop (countLeadingSpaces s) s

stripTrailingSpaces :: String -> String
stripTrailingSpaces s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    end = trimRightEnd cs len
  in
    if end == len then s else CU.slice 0 end s

isOnlyClosingQuotes :: String -> Boolean
isOnlyClosingQuotes s =
  let t = stripLeadingSpaces s
  in t == "\"\"\"" || t == "'''"
