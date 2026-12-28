module Prettier.Doc.Width
  ( getStringWidth
  , isWideCodePoint
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Enum (fromEnum)
import Data.Maybe (Maybe(..))
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU

-- | Compute terminal display width of a string, matching Prettier 3.9.4's
-- | `src/utilities/get-string-width.js`:
-- |   - Fast O(n) code-unit path for printable ASCII (`0x20..0x7E`), avoiding
-- |     surrogate-pair decoding on the 99% common case.
-- |   - Full Unicode path matching Prettier's `emoji-regex` + `narrow-emojis` +
-- |     `get-east-asian-width`: collapses ZWJ emoji chains, skin-tone modifiers,
-- |     regional indicator flag pairs, keycap sequences, tag sequences, and VS16
-- |     emoji presentation to width 2 (or 1 for standalone narrow emojis), skips
-- |     C0/C1 controls, U+0300..U+036F combining marks, and U+FE00..U+FE0F
-- |     variation selectors, and uses East Asian Wide/Fullwidth tables.
-- |     (Matches Prettier 3.9.4 exactly, including width 1 for U+200B and
-- |     non-Latin combining marks such as U+05B0 as in Prettier's own engine.)
getStringWidth :: String -> Int
getStringWidth s =
  let
    len = CU.length s
  in
    if len == 0 then 0
    else if isPrintableAscii s len then len
    else unicodeWidth s

isPrintableAscii :: String -> Int -> Boolean
isPrintableAscii s len = go 0
  where
  go i
    | i >= len = true
    | otherwise = case CU.charAt i s of
        Just ch ->
          let code = toCharCode ch
          in if code < 0x20 || code > 0x7E then false else go (i + 1)
        Nothing -> false

unicodeWidth :: String -> Int
unicodeWidth s =
  let
    cps = CP.toCodePointArray s
    n = Array.length cps
    cpAt idx = case Array.index cps idx of
      Just cp -> fromEnum cp
      Nothing -> -1
  in
    ST.run do
      wRef <- STRef.new 0
      iRef <- STRef.new 0
      ST.while
        ( do
            i <- STRef.read iRef
            pure (i < n)
        )
        do
          i <- STRef.read iRef
          let c = cpAt i
          -- 1. Keycap emoji sequence: [#*0-9] U+FE0F? U+20E3
          let
            keycapEnd =
              if isKeycapBase c then
                let c1 = cpAt (i + 1)
                in if c1 == 0x20E3 then i + 2
                   else if c1 == 0xFE0F && cpAt (i + 2) == 0x20E3 then i + 3
                   else -1
              else -1
          if keycapEnd >= 0 then do
            _ <- STRef.modify (_ + 2) wRef
            _ <- STRef.write keycapEnd iRef
            pure unit
          -- 2. Regional indicator pair (flag emoji): [U+1F1E6..U+1F1FF]{2}
          else if isRegionalIndicator c && isRegionalIndicator (cpAt (i + 1)) then do
            _ <- STRef.modify (_ + 2) wRef
            _ <- STRef.write (i + 2) iRef
            pure unit
          -- 3. Subdivision flag tag sequence: U+1F3F4 [U+E0020..U+E007E]+ U+E007F
          else if c == 0x1F3F4 && isTagChar (cpAt (i + 1)) then do
            let endTag = skipTagSequence cpAt (i + 1) n
            _ <- STRef.modify (_ + 2) wRef
            _ <- STRef.write endTag iRef
            pure unit
          -- 4. Emoji / ZWJ / modifier / VS16 sequence
          else if isEmojiStart c then do
            let endIdx = consumeEmojiSequence cpAt i n
            let seqLen = endIdx - i
            let w = if seqLen == 1 && isNarrowEmoji c then 1 else 2
            _ <- STRef.modify (_ + w) wRef
            _ <- STRef.write endIdx iRef
            pure unit
          -- 5. Fallback codepoint width matching Prettier's getStringWidth loop
          else do
            if c <= 31 || (c >= 127 && c <= 159) then pure unit
            else if c >= 768 && c <= 879 then pure unit
            else if c >= 65024 && c <= 65039 then pure unit
            else if isWideCodePoint c then do
              _ <- STRef.modify (_ + 2) wRef
              pure unit
            else do
              _ <- STRef.modify (_ + 1) wRef
              pure unit
            _ <- STRef.write (i + 1) iRef
            pure unit
      STRef.read wRef

isKeycapBase :: Int -> Boolean
isKeycapBase c = c == 0x23 || c == 0x2A || (c >= 0x30 && c <= 0x39)

isRegionalIndicator :: Int -> Boolean
isRegionalIndicator c = c >= 0x1F1E6 && c <= 0x1F1FF

isSkinToneModifier :: Int -> Boolean
isSkinToneModifier c = c >= 0x1F3FB && c <= 0x1F3FF

isTagChar :: Int -> Boolean
isTagChar c = c >= 0xE0020 && c <= 0xE007E

skipTagSequence :: (Int -> Int) -> Int -> Int -> Int
skipTagSequence cpAt idx n
  | idx >= n = idx
  | isTagChar (cpAt idx) = skipTagSequence cpAt (idx + 1) n
  | cpAt idx == 0xE007F = idx + 1
  | otherwise = idx

-- | Consume one emoji atom plus optional skin-tone modifier / VS16 and any
-- | ZWJ (U+200D)-chained emoji atoms.
consumeEmojiSequence :: (Int -> Int) -> Int -> Int -> Int
consumeEmojiSequence cpAt start n =
  let
    afterAtom = consumeEmojiAtom cpAt start n
  in
    consumeZwjTail cpAt afterAtom n

consumeEmojiAtom :: (Int -> Int) -> Int -> Int -> Int
consumeEmojiAtom cpAt idx n =
  let
    p1 = idx + 1
  in
    if p1 >= n then p1
    else
      let c1 = cpAt p1
      in if isSkinToneModifier c1 then p1 + 1
         else if c1 == 0xFE0F then
           if isSkinToneModifier (cpAt (p1 + 1)) then p1 + 2 else p1 + 1
         else p1

consumeZwjTail :: (Int -> Int) -> Int -> Int -> Int
consumeZwjTail cpAt idx n
  | idx + 1 < n && cpAt idx == 0x200D && isEmojiStart (cpAt (idx + 1)) =
      let nextEnd = consumeEmojiAtom cpAt (idx + 1) n
      in consumeZwjTail cpAt nextEnd n
  | otherwise = idx

isEmojiStart :: Int -> Boolean
isEmojiStart c = isNarrowEmoji c || isEmojiPresentation c

-- | Emoji code points with default emoji presentation (or pictographic bases
-- | that participate in skin-tone / ZWJ sequences).
isEmojiPresentation :: Int -> Boolean
isEmojiPresentation c
  | c >= 0x1F300 && c <= 0x1FAFF = not (isSkinToneModifier c)
  | c >= 0x231A && c <= 0x231B = true
  | c >= 0x23E9 && c <= 0x23EC = true
  | c == 0x23F0 || c == 0x23F3 = true
  | c >= 0x25FD && c <= 0x25FE = true
  | c == 0x2614 || c == 0x2615 = true
  | c >= 0x2648 && c <= 0x2653 = true
  | c == 0x267F || c == 0x2693 || c == 0x26A1 = true
  | c == 0x26AA || c == 0x26AB || c == 0x26BD || c == 0x26BE = true
  | c == 0x26C4 || c == 0x26C5 || c == 0x26CE || c == 0x26D4 = true
  | c == 0x26EA || c == 0x26F2 || c == 0x26F3 || c == 0x26F5 = true
  | c == 0x26FA || c == 0x26FD || c == 0x2705 = true
  | c == 0x270A || c == 0x270B || c == 0x2728 = true
  | c == 0x274C || c == 0x274E = true
  | c >= 0x2753 && c <= 0x2755 = true
  | c == 0x2757 = true
  | c >= 0x2795 && c <= 0x2797 = true
  | c == 0x27B0 || c == 0x27BF = true
  | c == 0x2B1B || c == 0x2B1C || c == 0x2B50 || c == 0x2B55 = true
  | c == 0x1F004 || c == 0x1F0CF || c == 0x1F18E = true
  | c >= 0x1F191 && c <= 0x1F19A = true
  | c >= 0x1F201 && c <= 0x1F251 = true
  | otherwise = false

-- | Exact `narrow-emojis` code point set used by Prettier 3.9.4.
isNarrowEmoji :: Int -> Boolean
isNarrowEmoji c
  | c < 0xA9 || c > 0x1F6F3 = false
  | otherwise = inPairs narrowEmojiRanges c

narrowEmojiRanges :: Array Int
narrowEmojiRanges =
  [ 0x00A9, 0x00A9
  , 0x00AE, 0x00AE
  , 0x203C, 0x203C
  , 0x2049, 0x2049
  , 0x2122, 0x2122
  , 0x2139, 0x2139
  , 0x2194, 0x2199
  , 0x21A9, 0x21AA
  , 0x2328, 0x2328
  , 0x23CF, 0x23CF
  , 0x23ED, 0x23EF
  , 0x23F1, 0x23F2
  , 0x23F8, 0x23FA
  , 0x24C2, 0x24C2
  , 0x25AA, 0x25AB
  , 0x25B6, 0x25B6
  , 0x25C0, 0x25C0
  , 0x25FB, 0x25FC
  , 0x2600, 0x2604
  , 0x260E, 0x260E
  , 0x2611, 0x2611
  , 0x2618, 0x2618
  , 0x261D, 0x261D
  , 0x2620, 0x2620
  , 0x2622, 0x2623
  , 0x2626, 0x2626
  , 0x262A, 0x262A
  , 0x262E, 0x262F
  , 0x2638, 0x263A
  , 0x2640, 0x2640
  , 0x2642, 0x2642
  , 0x265F, 0x2660
  , 0x2663, 0x2663
  , 0x2665, 0x2666
  , 0x2668, 0x2668
  , 0x267B, 0x267B
  , 0x267E, 0x267E
  , 0x2692, 0x2692
  , 0x2694, 0x2697
  , 0x2699, 0x2699
  , 0x269B, 0x269C
  , 0x26A0, 0x26A0
  , 0x26A7, 0x26A7
  , 0x26B0, 0x26B1
  , 0x26C8, 0x26C8
  , 0x26CF, 0x26CF
  , 0x26D1, 0x26D1
  , 0x26D3, 0x26D3
  , 0x26E9, 0x26E9
  , 0x26F0, 0x26F1
  , 0x26F4, 0x26F4
  , 0x26F7, 0x26F9
  , 0x2702, 0x2702
  , 0x2708, 0x2709
  , 0x270C, 0x270D
  , 0x270F, 0x270F
  , 0x2712, 0x2712
  , 0x2714, 0x2714
  , 0x2716, 0x2716
  , 0x271D, 0x271D
  , 0x2721, 0x2721
  , 0x2733, 0x2734
  , 0x2744, 0x2744
  , 0x2747, 0x2747
  , 0x2763, 0x2764
  , 0x27A1, 0x27A1
  , 0x2934, 0x2935
  , 0x2B05, 0x2B07
  , 0x1F170, 0x1F171
  , 0x1F17E, 0x1F17F
  , 0x1F321, 0x1F321
  , 0x1F324, 0x1F32C
  , 0x1F336, 0x1F336
  , 0x1F37D, 0x1F37D
  , 0x1F396, 0x1F397
  , 0x1F399, 0x1F39B
  , 0x1F39E, 0x1F39F
  , 0x1F3CD, 0x1F3CE
  , 0x1F3D4, 0x1F3DF
  , 0x1F3F3, 0x1F3F3
  , 0x1F3F5, 0x1F3F5
  , 0x1F3F7, 0x1F3F7
  , 0x1F43F, 0x1F43F
  , 0x1F441, 0x1F441
  , 0x1F4FD, 0x1F4FD
  , 0x1F549, 0x1F54A
  , 0x1F56F, 0x1F570
  , 0x1F573, 0x1F573
  , 0x1F576, 0x1F579
  , 0x1F587, 0x1F587
  , 0x1F58A, 0x1F58D
  , 0x1F5A5, 0x1F5A5
  , 0x1F5A8, 0x1F5A8
  , 0x1F5B1, 0x1F5B2
  , 0x1F5BC, 0x1F5BC
  , 0x1F5C2, 0x1F5C4
  , 0x1F5D1, 0x1F5D3
  , 0x1F5DC, 0x1F5DE
  , 0x1F5E1, 0x1F5E1
  , 0x1F5E3, 0x1F5E3
  , 0x1F5E8, 0x1F5E8
  , 0x1F5EF, 0x1F5EF
  , 0x1F5F3, 0x1F5F3
  , 0x1F5FA, 0x1F5FA
  , 0x1F6CB, 0x1F6CB
  , 0x1F6CD, 0x1F6CF
  , 0x1F6E0, 0x1F6E5
  , 0x1F6E9, 0x1F6E9
  , 0x1F6F0, 0x1F6F0
  , 0x1F6F3, 0x1F6F3
  ]

-- | East Asian Fullwidth and Wide ranges aligned with Prettier's `get-east-asian-width`.
isWideCodePoint :: Int -> Boolean
isWideCodePoint c
  | c >= 0x4E00 && c <= 0x9FFF = true
  | c < 4352 || c > 262141 = false
  | c == 12288 = true
  | c >= 65281 && c <= 65376 = true
  | c >= 65504 && c <= 65510 = true
  | otherwise = inPairs wideRanges c

inPairs :: Array Int -> Int -> Boolean
inPairs ranges cp = ST.run do
  let count = Array.length ranges / 2
  loRef <- STRef.new 0
  hiRef <- STRef.new (count - 1)
  foundRef <- STRef.new false
  ST.while
    ( do
        lo <- STRef.read loRef
        hi <- STRef.read hiRef
        f <- STRef.read foundRef
        pure (not f && lo <= hi)
    )
    do
      lo <- STRef.read loRef
      hi <- STRef.read hiRef
      let mid = (lo + hi) / 2
      let idx = mid * 2
      case Array.index ranges idx, Array.index ranges (idx + 1) of
        Just start, Just end ->
          if cp < start then do
            _ <- STRef.write (mid - 1) hiRef
            pure unit
          else if cp > end then do
            _ <- STRef.write (mid + 1) loRef
            pure unit
          else do
            _ <- STRef.write true foundRef
            pure unit
        _, _ -> do
          _ <- STRef.write (-1) hiRef
          pure unit
  STRef.read foundRef

wideRanges :: Array Int
wideRanges =
  [ 4352, 4447
  , 8986, 8987
  , 9001, 9002
  , 9193, 9196
  , 9200, 9200
  , 9203, 9203
  , 9725, 9726
  , 9748, 9749
  , 9776, 9783
  , 9800, 9811
  , 9855, 9855
  , 9866, 9871
  , 9875, 9875
  , 9889, 9889
  , 9898, 9899
  , 9917, 9918
  , 9924, 9925
  , 9934, 9934
  , 9940, 9940
  , 9962, 9962
  , 9970, 9971
  , 9973, 9973
  , 9978, 9978
  , 9981, 9981
  , 9989, 9989
  , 9994, 9995
  , 10024, 10024
  , 10060, 10060
  , 10062, 10062
  , 10067, 10069
  , 10071, 10071
  , 10133, 10135
  , 10160, 10160
  , 10175, 10175
  , 11035, 11036
  , 11088, 11088
  , 11093, 11093
  , 11904, 11929
  , 11931, 12019
  , 12032, 12245
  , 12272, 12287
  , 12289, 12350
  , 12353, 12438
  , 12441, 12543
  , 12549, 12591
  , 12593, 12686
  , 12688, 12773
  , 12783, 12830
  , 12832, 12871
  , 12880, 42124
  , 42128, 42182
  , 43360, 43388
  , 44032, 55203
  , 63744, 64255
  , 65040, 65049
  , 65072, 65106
  , 65108, 65126
  , 65128, 65131
  , 94176, 94180
  , 94192, 94198
  , 94208, 101589
  , 101631, 101662
  , 101760, 101874
  , 110576, 110579
  , 110581, 110587
  , 110589, 110590
  , 110592, 110882
  , 110898, 110898
  , 110928, 110930
  , 110933, 110933
  , 110948, 110951
  , 110960, 111355
  , 119552, 119638
  , 119648, 119670
  , 126980, 126980
  , 127183, 127183
  , 127374, 127374
  , 127377, 127386
  , 127488, 127490
  , 127504, 127547
  , 127552, 127560
  , 127568, 127569
  , 127584, 127589
  , 127744, 127776
  , 127789, 127797
  , 127799, 127868
  , 127870, 127891
  , 127904, 127946
  , 127951, 127955
  , 127968, 127984
  , 127988, 127988
  , 127992, 128062
  , 128064, 128064
  , 128066, 128252
  , 128255, 128317
  , 128331, 128334
  , 128336, 128359
  , 128378, 128378
  , 128405, 128406
  , 128420, 128420
  , 128507, 128591
  , 128640, 128709
  , 128716, 128716
  , 128720, 128722
  , 128725, 128728
  , 128732, 128735
  , 128747, 128748
  , 128756, 128764
  , 128992, 129003
  , 129008, 129008
  , 129292, 129338
  , 129340, 129349
  , 129351, 129535
  , 129648, 129660
  , 129664, 129674
  , 129678, 129734
  , 129736, 129736
  , 129741, 129756
  , 129759, 129770
  , 129775, 129784
  , 131072, 196605
  , 196608, 262141
  ]
