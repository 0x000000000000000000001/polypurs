module CMark.Inlines.Autolink
  ( autolinkIInlines
  , flattenIInlines
  , pushMerged
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.String as String
import Partial.Unsafe (unsafePartial)
import CMark.AST (Inline(..))
import CMark.Inlines.Arena (IInline(..))
import CMark.Scanner (sliceString, toCodes)
import CMark.Unicode (isAsciiAlphaNum, isUnicodeWhitespace)

pushMerged :: forall r. STArray r Inline -> Inline -> ST r Unit
pushMerged out val = case val of
  Text "" -> pure unit
  Text s -> do
    len <- STArray.length out
    if len > 0 then do
      last <- unsafePartial (STArrayP.peek (len - 1) out)
      case last of
        Text prev -> unsafePartial (STArrayP.poke (len - 1) (Text (prev <> s)) out)
        _ -> void (STArray.push val out)
    else
      void (STArray.push val out)
  _ -> void (STArray.push val out)

isAutolinkBoundaryBefore :: Int -> Boolean
isAutolinkBoundaryBefore c =
  c == -1
    || isUnicodeWhitespace c
    || c == 40 -- (
    || c == 42 -- *
    || c == 95 -- _
    || c == 126 -- ~
    || c == 91 -- [

isValidDomainChar :: Int -> Boolean
isValidDomainChar c = isAsciiAlphaNum c || c == 45 || c == 95 || c == 46 -- - _ .

isValidGfmEmailChar :: Int -> Boolean
isValidGfmEmailChar c = isAsciiAlphaNum c || c == 46 || c == 45 || c == 95 || c == 43 -- . - _ +

countOpens :: Array Int -> Int -> Int -> Int -> Int
countOpens codes i end acc
  | i >= end = acc
  | unsafePartial (Array.unsafeIndex codes i) == 40 = countOpens codes (i + 1) end (acc + 1)
  | otherwise = countOpens codes (i + 1) end acc

countCloses :: Array Int -> Int -> Int -> Int -> Int
countCloses codes i end acc
  | i >= end = acc
  | unsafePartial (Array.unsafeIndex codes i) == 41 = countCloses codes (i + 1) end (acc + 1)
  | otherwise = countCloses codes (i + 1) end acc

findEntityAmpBack :: Array Int -> Int -> Int -> Int
findEntityAmpBack codes start j
  | j < start = -1
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes j)
      in
        if c == 38 then j
        else if isAsciiAlphaNum c then findEntityAmpBack codes start (j - 1)
        else -1

trimGfmUrlEndLoop :: Array Int -> Int -> Int -> Int -> Int -> Int
trimGfmUrlEndLoop codes start e opens closes
  | e <= start = e
  | otherwise =
      let lastC = unsafePartial (Array.unsafeIndex codes (e - 1))
      in
        if lastC == 63 || lastC == 33 || lastC == 46 || lastC == 44 || lastC == 58 || lastC == 42 || lastC == 95 || lastC == 126 then
          trimGfmUrlEndLoop codes start (e - 1) opens closes
        else if lastC == 41 then
          if closes > opens then trimGfmUrlEndLoop codes start (e - 1) opens (closes - 1) else e
        else if lastC == 59 then
          let amp = findEntityAmpBack codes start (e - 2)
          in if amp >= start && amp < e - 2 then trimGfmUrlEndLoop codes start amp opens closes else e
        else
          e

-- Strip GFM 0.29 Section 6.9 trailing punctuation, unmatched closing parens, and trailing &alnum; suffixes.
trimGfmUrlEnd :: Array Int -> Int -> Int -> Int
trimGfmUrlEnd codes start end =
  let
    opens = countOpens codes start end 0
    closes = countCloses codes start end 0
  in
    trimGfmUrlEndLoop codes start end opens closes

scanDomainChars :: Array Int -> Int -> Int -> Int
scanDomainChars codes i limit
  | i >= limit = i
  | isValidDomainChar (unsafePartial (Array.unsafeIndex codes i)) = scanDomainChars codes (i + 1) limit
  | otherwise = i

trimTrailingDots :: Array Int -> Int -> Int -> Int
trimTrailingDots codes start e
  | e <= start = e
  | unsafePartial (Array.unsafeIndex codes (e - 1)) == 46 = trimTrailingDots codes start (e - 1)
  | otherwise = e

patDot :: String.Pattern
patDot = String.Pattern "."

patUnderscore :: String.Pattern
patUnderscore = String.Pattern "_"

scanGfmDomainBounded :: Array Int -> Int -> Int -> Int
scanGfmDomainBounded codes start limit =
  let
    rawEnd = scanDomainChars codes start limit
    domEnd = trimTrailingDots codes start rawEnd
    domStr = sliceString codes start domEnd
    parts = String.split patDot domStr
    plen = Array.length parts
  in
    if plen < 2 then -1
    else
      let
        last1 = unsafePartial (Array.unsafeIndex parts (plen - 1))
        last2 = unsafePartial (Array.unsafeIndex parts (plen - 2))
        nonEmpty = Array.all (\p -> String.length p > 0) parts
      in
        if nonEmpty && not (String.contains patUnderscore last1) && not (String.contains patUnderscore last2) then domEnd
        else -1

scanGfmEmailDomain :: Array Int -> Int -> Int
scanGfmEmailDomain codes start =
  let
    len = Array.length codes
    rawEnd = scanDomainChars codes start len
    domEnd = trimTrailingDots codes start rawEnd
  in
    if domEnd <= start then -1
    else
      let
        lastCh = unsafePartial (Array.unsafeIndex codes (domEnd - 1))
        domStr = sliceString codes start domEnd
        parts = String.split patDot domStr
        nonEmpty = Array.all (\p -> String.length p > 0) parts
      in
        if Array.length parts >= 2 && nonEmpty && lastCh /= 45 && lastCh /= 95 then domEnd
        else -1

scanLocalEmail :: Array Int -> Int -> Int -> Int
scanLocalEmail codes len j
  | j >= len = j
  | isValidGfmEmailChar (unsafePartial (Array.unsafeIndex codes j)) = scanLocalEmail codes len (j + 1)
  | otherwise = j

scanEmailAfter :: Array Int -> Int -> Int
scanEmailAfter codes start =
  let
    len = Array.length codes
    atPos = scanLocalEmail codes len start
  in
    if atPos > start && atPos < len then
      if unsafePartial (Array.unsafeIndex codes atPos) == 64 then
        scanGfmEmailDomain codes (atPos + 1)
      else -1
    else -1

isXmppResChar :: Int -> Boolean
isXmppResChar c = isAsciiAlphaNum c || c == 64 || c == 46

scanXmppRes :: Array Int -> Int -> Int -> Int
scanXmppRes codes len j
  | j >= len = j
  | isXmppResChar (unsafePartial (Array.unsafeIndex codes j)) = scanXmppRes codes len (j + 1)
  | otherwise = j

scanXmppAfter :: Array Int -> Int -> Int
scanXmppAfter codes start =
  let
    emailEnd = scanEmailAfter codes start
    len = Array.length codes
  in
    if emailEnd <= start then -1
    else if emailEnd < len then
      if unsafePartial (Array.unsafeIndex codes emailEnd) == 47 then
        let
          rawResEnd = scanXmppRes codes len (emailEnd + 1)
          resEnd = trimTrailingDots codes (emailEnd + 1) rawResEnd
        in
          if resEnd > emailEnd + 1 then resEnd else emailEnd
      else emailEnd
    else emailEnd

scanUrlRestLoop :: Array Int -> Int -> Int -> Int
scanUrlRestLoop codes len i
  | i >= len = i
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c <= 32 || c == 60 || isUnicodeWhitespace c then i
        else scanUrlRestLoop codes len (i + 1)

scanEmailBack :: Array Int -> Int -> Int -> Int
scanEmailBack codes textStart j
  | j <= textStart = textStart
  | isValidGfmEmailChar (unsafePartial (Array.unsafeIndex codes (j - 1))) = scanEmailBack codes textStart (j - 1)
  | otherwise = j

matchWwwAt :: Array Int -> Int -> Int -> Boolean
matchWwwAt codes len i =
  if i + 4 > len then false
  else
    unsafePartial (Array.unsafeIndex codes i) == 119
      && unsafePartial (Array.unsafeIndex codes (i + 1)) == 119
      && unsafePartial (Array.unsafeIndex codes (i + 2)) == 119
      && unsafePartial (Array.unsafeIndex codes (i + 3)) == 46

matchHttpAt :: Array Int -> Int -> Int -> Boolean
matchHttpAt codes len i =
  if i + 7 > len then false
  else
    unsafePartial (Array.unsafeIndex codes i) == 104
      && unsafePartial (Array.unsafeIndex codes (i + 1)) == 116
      && unsafePartial (Array.unsafeIndex codes (i + 2)) == 116
      && unsafePartial (Array.unsafeIndex codes (i + 3)) == 112
      && unsafePartial (Array.unsafeIndex codes (i + 4)) == 58
      && unsafePartial (Array.unsafeIndex codes (i + 5)) == 47
      && unsafePartial (Array.unsafeIndex codes (i + 6)) == 47

matchHttpsAt :: Array Int -> Int -> Int -> Boolean
matchHttpsAt codes len i =
  if i + 8 > len then false
  else
    unsafePartial (Array.unsafeIndex codes i) == 104
      && unsafePartial (Array.unsafeIndex codes (i + 1)) == 116
      && unsafePartial (Array.unsafeIndex codes (i + 2)) == 116
      && unsafePartial (Array.unsafeIndex codes (i + 3)) == 112
      && unsafePartial (Array.unsafeIndex codes (i + 4)) == 115
      && unsafePartial (Array.unsafeIndex codes (i + 5)) == 58
      && unsafePartial (Array.unsafeIndex codes (i + 6)) == 47
      && unsafePartial (Array.unsafeIndex codes (i + 7)) == 47

matchMailtoAt :: Array Int -> Int -> Int -> Boolean
matchMailtoAt codes len i =
  if i + 7 > len then false
  else
    unsafePartial (Array.unsafeIndex codes i) == 109
      && unsafePartial (Array.unsafeIndex codes (i + 1)) == 97
      && unsafePartial (Array.unsafeIndex codes (i + 2)) == 105
      && unsafePartial (Array.unsafeIndex codes (i + 3)) == 108
      && unsafePartial (Array.unsafeIndex codes (i + 4)) == 116
      && unsafePartial (Array.unsafeIndex codes (i + 5)) == 111
      && unsafePartial (Array.unsafeIndex codes (i + 6)) == 58

matchXmppAt :: Array Int -> Int -> Int -> Boolean
matchXmppAt codes len i =
  if i + 5 > len then false
  else
    unsafePartial (Array.unsafeIndex codes i) == 120
      && unsafePartial (Array.unsafeIndex codes (i + 1)) == 109
      && unsafePartial (Array.unsafeIndex codes (i + 2)) == 112
      && unsafePartial (Array.unsafeIndex codes (i + 3)) == 112
      && unsafePartial (Array.unsafeIndex codes (i + 4)) == 58

tryMatchAutolinkAt :: Array Int -> Int -> Int -> Int -> Boolean -> Boolean -> { kind :: Int, start :: Int, end :: Int }
tryMatchAutolinkAt codes len i textStart allowStart boundary =
  let c = unsafePartial (Array.unsafeIndex codes i)
  in
    if boundary && c == 104 then
      if matchHttpsAt codes len i then
        let
          rawEnd = scanUrlRestLoop codes len (i + 8)
          end = trimGfmUrlEnd codes i rawEnd
          domEnd = if end > i + 8 then scanGfmDomainBounded codes (i + 8) end else -1
        in
          if domEnd > i + 8 then { kind: 1, start: i, end } else { kind: 0, start: i, end: i }
      else if matchHttpAt codes len i then
        let
          rawEnd = scanUrlRestLoop codes len (i + 7)
          end = trimGfmUrlEnd codes i rawEnd
          domEnd = if end > i + 7 then scanGfmDomainBounded codes (i + 7) end else -1
        in
          if domEnd > i + 7 then { kind: 1, start: i, end } else { kind: 0, start: i, end: i }
      else
        { kind: 0, start: i, end: i }
    else if boundary && c == 119 && matchWwwAt codes len i then
      let
        rawEnd = scanUrlRestLoop codes len (i + 4)
        end = trimGfmUrlEnd codes i rawEnd
        domEnd = if end > i + 4 then scanGfmDomainBounded codes (i + 4) end else -1
      in
        if domEnd > i + 4 then { kind: 2, start: i, end } else { kind: 0, start: i, end: i }
    else if boundary && c == 109 && matchMailtoAt codes len i then
      let emailEnd = scanEmailAfter codes (i + 7)
      in if emailEnd > i + 7 then { kind: 1, start: i, end: emailEnd } else { kind: 0, start: i, end: i }
    else if boundary && c == 120 && matchXmppAt codes len i then
      let xmppEnd = scanXmppAfter codes (i + 5)
      in if xmppEnd > i + 5 then { kind: 1, start: i, end: xmppEnd } else { kind: 0, start: i, end: i }
    else if c == 64 && i > textStart then
      let
        emailStart = scanEmailBack codes textStart i
        emailEnd = scanGfmEmailDomain codes (i + 1)
        bBefore = if emailStart == 0 then allowStart else isAutolinkBoundaryBefore (unsafePartial (Array.unsafeIndex codes (emailStart - 1)))
      in
        if emailStart < i && bBefore && emailEnd > i + 1 then { kind: 3, start: emailStart, end: emailEnd }
        else { kind: 0, start: i, end: i }
    else
      { kind: 0, start: i, end: i }

hasAutolinkTrigger :: Array Int -> Int -> Int -> Boolean
hasAutolinkTrigger codes len i
  | i >= len = false
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 58 || c == 46 || c == 64 then true
        else hasAutolinkTrigger codes len (i + 1)

autolinkText :: Boolean -> String -> Array Inline
autolinkText allowStart s =
  let
    codes = toCodes s
    len = Array.length codes
  in
    if not (hasAutolinkTrigger codes len 0) then
      if s == "" then [] else [ Text s ]
    else ST.run do
      out <- STArray.new
      textStartRef <- Ref.new 0
      iRef <- Ref.new 0
      ST.while (map (\i -> i < len) (Ref.read iRef)) do
        i <- Ref.read iRef
        textStart <- Ref.read textStartRef
        let
          boundary =
            if i == 0 then allowStart
            else isAutolinkBoundaryBefore (unsafePartial (Array.unsafeIndex codes (i - 1)))
        let m = tryMatchAutolinkAt codes len i textStart allowStart boundary
        if m.kind == 0 then
          void (Ref.write (i + 1) iRef)
        else do
          if m.start > textStart then
            pushMerged out (Text (sliceString codes textStart m.start))
          else
            pure unit
          let label = sliceString codes m.start m.end
          let
            dest =
              if m.kind == 2 then "http://" <> label
              else if m.kind == 3 then "mailto:" <> label
              else label
          void (STArray.push (Link { dest, title: "", children: [ Text label ] }) out)
          void (Ref.write m.end textStartRef)
          void (Ref.write m.end iRef)
      textStart <- Ref.read textStartRef
      if len > textStart then
        pushMerged out (Text (sliceString codes textStart len))
      else
        pure unit
      STArray.unsafeFreeze out

flattenIInlines :: Array Int -> Array IInline -> Array Inline
flattenIInlines codes inlines =
  let len = Array.length inlines
  in
    if len == 0 then []
    else if len == 1 then
      case unsafePartial (Array.unsafeIndex inlines 0) of
        IRawSlice lo hi -> if lo >= hi then [] else [ Text (sliceString codes lo hi) ]
        IRawText s -> if s == "" then [] else [ Text s ]
        IFixedText s -> if s == "" then [] else [ Text s ]
        ISoftBreak -> [ SoftBreak ]
        IHardBreak -> [ HardBreak ]
        ICodeSpanSlice lo hi -> [ CodeSpan (sliceString codes lo hi) ]
        ICodeSpan s -> [ CodeSpan s ]
        IHtmlInline s -> [ HtmlInline s ]
        IEmph cs -> [ Emph (flattenIInlines codes cs) ]
        IStrong cs -> [ Strong (flattenIInlines codes cs) ]
        IDel cs -> [ Del (flattenIInlines codes cs) ]
        ILink l -> [ Link (l { children = flattenIInlines codes l.children }) ]
        IImage img -> [ Image (img { children = flattenIInlines codes img.children }) ]
    else ST.run do
      out <- STArray.new
      ST.for 0 len \i ->
        case unsafePartial (Array.unsafeIndex inlines i) of
          IRawSlice lo hi -> if lo < hi then pushMerged out (Text (sliceString codes lo hi)) else pure unit
          IRawText s -> pushMerged out (Text s)
          IFixedText s -> pushMerged out (Text s)
          ISoftBreak -> void (STArray.push SoftBreak out)
          IHardBreak -> void (STArray.push HardBreak out)
          ICodeSpanSlice lo hi -> void (STArray.push (CodeSpan (sliceString codes lo hi)) out)
          ICodeSpan s -> void (STArray.push (CodeSpan s) out)
          IHtmlInline s -> void (STArray.push (HtmlInline s) out)
          IEmph cs -> void (STArray.push (Emph (flattenIInlines codes cs)) out)
          IStrong cs -> void (STArray.push (Strong (flattenIInlines codes cs)) out)
          IDel cs -> void (STArray.push (Del (flattenIInlines codes cs)) out)
          ILink l -> void (STArray.push (Link (l { children = flattenIInlines codes l.children })) out)
          IImage img -> void (STArray.push (Image (img { children = flattenIInlines codes img.children })) out)
      STArray.unsafeFreeze out

-- GFM Extended Autolinks (Section 6.9):
-- Applied only to unescaped raw text outside of existing Links and CodeSpans,
-- tracking whether index 0 of each text span sits on a valid autolink boundary.
autolinkIInlines :: Array Int -> Boolean -> Array IInline -> Array Inline
autolinkIInlines codes initAllow inlines = ST.run do
  out <- STArray.new
  allowRef <- Ref.new initAllow
  ST.for 0 (Array.length inlines) \i -> do
    allow <- Ref.read allowRef
    case unsafePartial (Array.unsafeIndex inlines i) of
      IRawSlice _ _ -> pure unit
      IRawText s -> do
        let linked = autolinkText allow s
        ST.for 0 (Array.length linked) \k ->
          pushMerged out (unsafePartial (Array.unsafeIndex linked k))
        void (Ref.write false allowRef)
      IFixedText s -> do
        pushMerged out (Text s)
        void (Ref.write false allowRef)
      ISoftBreak -> do
        void (STArray.push SoftBreak out)
        void (Ref.write true allowRef)
      IHardBreak -> do
        void (STArray.push HardBreak out)
        void (Ref.write true allowRef)
      ICodeSpanSlice _ _ -> pure unit
      ICodeSpan s -> do
        void (STArray.push (CodeSpan s) out)
        void (Ref.write false allowRef)
      IHtmlInline s -> do
        void (STArray.push (HtmlInline s) out)
        void (Ref.write false allowRef)
      IEmph cs -> do
        void (STArray.push (Emph (autolinkIInlines codes true cs)) out)
        void (Ref.write true allowRef)
      IStrong cs -> do
        void (STArray.push (Strong (autolinkIInlines codes true cs)) out)
        void (Ref.write true allowRef)
      IDel cs -> do
        void (STArray.push (Del (autolinkIInlines codes true cs)) out)
        void (Ref.write true allowRef)
      ILink l -> do
        void (STArray.push (Link (l { children = flattenIInlines codes l.children })) out)
        void (Ref.write false allowRef)
      IImage img -> do
        void (STArray.push (Image (img { children = autolinkIInlines codes true img.children })) out)
        void (Ref.write false allowRef)
  STArray.unsafeFreeze out
