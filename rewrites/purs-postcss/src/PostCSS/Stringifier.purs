module PostCSS.Stringifier
  ( stringify
  , stringifyNode
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Enum (fromEnum)
import Data.Int.Bits ((.&.), zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Data.String.Common as SCommon
import Data.String.Pattern (Pattern(..))
import Partial.Unsafe (unsafePartial)
import PostCSS.Ast
  ( Node(..)
  , RawValue(..)
  , Root
  , bitAfter
  , bitAfterName
  , bitBefore
  , bitBetween
  , bitImportant
  , bitIndent
  , bitLeft
  , bitOwnSemicolon
  , bitRight
  , bitSemicolon
  , hasFlag
  )
import PostCSS.Source (Source, byteAt, fromString, isAtNameEndByte, jsWhitespaceWidth, sliceSpan, stripNonSpace, trimTrailingNonNewline, utf8CharWidth)

-- Lazy convention-detection cache (mirrors PostCSS `root.rawCache`).
-- Allocated only when a synthesized/raw-less node actually needs fallback detection.
type RawCache r =
  { beforeDecl :: STRef r (Maybe String)
  , beforeComment :: STRef r (Maybe String)
  , beforeRule :: STRef r (Maybe String)
  , beforeClose :: STRef r (Maybe String)
  , beforeOpen :: STRef r (Maybe String)
  , colon :: STRef r (Maybe String)
  , commentLeft :: STRef r (Maybe String)
  , commentRight :: STRef r (Maybe String)
  , emptyBody :: STRef r (Maybe String)
  , indent :: STRef r (Maybe String)
  , semicolon :: STRef r (Maybe Boolean)
  }

getOrInitCache :: forall r. STRef r (Maybe (RawCache r)) -> ST r (RawCache r)
getOrInitCache ref = do
  m <- STRef.read ref
  case m of
    Just c -> pure c
    Nothing -> do
      beforeDecl <- STRef.new Nothing
      beforeComment <- STRef.new Nothing
      beforeRule <- STRef.new Nothing
      beforeClose <- STRef.new Nothing
      beforeOpen <- STRef.new Nothing
      colon <- STRef.new Nothing
      commentLeft <- STRef.new Nothing
      commentRight <- STRef.new Nothing
      emptyBody <- STRef.new Nothing
      indent <- STRef.new Nothing
      semicolon <- STRef.new Nothing
      let
        c =
          { beforeDecl
          , beforeComment
          , beforeRule
          , beforeClose
          , beforeOpen
          , colon
          , commentLeft
          , commentRight
          , emptyBody
          , indent
          , semicolon
          }
      _ <- STRef.write (Just c) ref
      pure c

-- | Mirrors PostCSS `isCustomProperty(node)` in `stringifier.js`:
-- | `prop.startsWith('--')` and `before` does not end with a non-(whitespace|`;`) char.
isCustomPropertyDecl :: String -> String -> Int -> Boolean
isCustomPropertyDecl prop before rf =
  if SCU.take 2 prop /= "--" then false
  else if not (hasFlag rf bitBefore) then true
  else if before == "" then true
  else
    let
      src = fromString before
      len = src.len
      b = byteAt src.bytes (len - 1)
    in
      if b < 0x80 then
        b == 59 || b == 32 || (b >= 9 && b <= 13)
      else
        let lead = findLeadBack src.bytes (len - 1)
        in jsWhitespaceWidth src.bytes lead len == len - lead

findLeadBack :: Array Int -> Int -> Int
findLeadBack bytes i
  | i <= 0 = 0
  | otherwise =
      let b = byteAt bytes i
      in if b >= 0x80 && b < 0xC0 then findLeadBack bytes (i - 1) else i

-- | Serialize a PostCSS `Root` AST into CSS matching `postcss` byte-for-byte.
-- | When all nodes carry explicit raws (100% of parsed CSS and transform outputs), uses the
-- | pure `formatRootPure` fast path (compiled to single-buffer `&mut String` `__into` in purust
-- | and balanced 4-way ConsString in purjs). Falls back to `emitBody` + lazy `RawCache` for
-- | synthesized ASTs needing PostCSS convention detection.
stringify :: Root -> String
stringify root =
  let
    n = Array.length root.nodes
    canUsePure =
      (root.rawFlags .&. 12) == 12
        && allNodesHaveRaws root.nodes n 0
  in
    if canUsePure then
      formatRootPure root n
    else
      ST.run do
        out <- STArray.new
        cacheRef <- STRef.new (Nothing :: Maybe (RawCache _))
        if root.hasBOM then do
          _ <- STArray.push "\xFEFF" out
          pure unit
        else
          pure unit
        emitBody root cacheRef out root.nodes (hasFlag root.rawFlags bitSemicolon) root.semicolon 0 true
        if hasFlag root.rawFlags bitAfter && root.after /= "" then do
          _ <- STArray.push root.after out
          pure unit
        else
          pure unit
        arr <- STArray.unsafeFreeze out
        pure (SCommon.joinWith "" arr)

-- | Non-recursive `__vborrow` slice check for leaf declaration containers (99% of CSS rules).
-- | Returns `1` if all children are NodeDecls with explicit before/between raws,
-- | `0` if a non-decl child is encountered (caller falls back to general `allNodesHaveRaws`),
-- | `-1` if a decl is missing required raws.
checkLeafDeclsHaveRaws :: Array Node -> Int -> Int -> Int
checkLeafDeclsHaveRaws arr n i
  | i >= n = 1
  | otherwise =
      case unsafePartial (Array.unsafeIndex arr i) of
        NodeDecl _ _ _ _ _ _ _ rf _ _ ->
          if (rf .&. 3) == 3 then checkLeafDeclsHaveRaws arr n (i + 1) else -1
        _ -> 0

allNodesHaveRaws :: Array Node -> Int -> Int -> Boolean
allNodesHaveRaws arr n i
  | i >= n = true
  | otherwise =
      case unsafePartial (Array.unsafeIndex arr i) of
        NodeDecl _ _ _ _ _ _ _ rf _ _ ->
          if (rf .&. 3) == 3 then allNodesHaveRaws arr n (i + 1) else false
        NodeRule _ ns _ _ _ _ _ _ rf _ _ ->
          let cn = Array.length ns
          in
            if cn == 0 then
              if (rf .&. 7) == 7 then allNodesHaveRaws arr n (i + 1) else false
            else if (rf .&. 15) == 15 then
              let leaf = checkLeafDeclsHaveRaws ns cn 0
              in
                if leaf == 1 then allNodesHaveRaws arr n (i + 1)
                else if leaf == 0 && allNodesHaveRaws ns cn 0 then allNodesHaveRaws arr n (i + 1)
                else false
            else false
        NodeAtRule _ _ mNs _ _ _ _ _ _ rf _ _ ->
          case mNs of
            Nothing ->
              if (rf .&. 1) == 1 then allNodesHaveRaws arr n (i + 1) else false
            Just ns ->
              let cn = Array.length ns
              in
                if cn == 0 then
                  if (rf .&. 7) == 7 then allNodesHaveRaws arr n (i + 1) else false
                else if (rf .&. 15) == 15 then
                  let leaf = checkLeafDeclsHaveRaws ns cn 0
                  in
                    if leaf == 1 then allNodesHaveRaws arr n (i + 1)
                    else if leaf == 0 && allNodesHaveRaws ns cn 0 then allNodesHaveRaws arr n (i + 1)
                    else false
                else false
        NodeComment _ _ _ _ rf _ _ ->
          if (rf .&. 385) == 385 then allNodesHaveRaws arr n (i + 1) else false

formatRootPure :: Root -> Int -> String
formatRootPure root n =
  if n == 0 then
    (if root.hasBOM then "\xFEFF" else "") <> root.after
  else
    let
      nodes = root.nodes
      lastIdx = n - 1
      lastNonComment =
        case unsafePartial (Array.unsafeIndex nodes lastIdx) of
          NodeComment _ _ _ _ _ _ _ -> findLastNonComment nodes (lastIdx - 1)
          _ -> lastIdx
    in
      (if root.hasBOM then "\xFEFF" else "")
        <> formatNodesPure nodes 0 n lastIdx lastNonComment root.semicolon
        <> root.after

formatChildNodes :: Array Node -> Boolean -> String
formatChildNodes ns semi =
  let cn = Array.length ns
  in
    if cn == 0 then ""
    else
      let
        cLastIdx = cn - 1
        cLastNonComment =
          case unsafePartial (Array.unsafeIndex ns cLastIdx) of
            NodeComment _ _ _ _ _ _ _ -> findLastNonComment ns (cLastIdx - 1)
            _ -> cLastIdx
      in
        formatNodesPure ns 0 cn cLastIdx cLastNonComment semi

formatNodesPure :: Array Node -> Int -> Int -> Int -> Int -> Boolean -> String
formatNodesPure nodes lo hi lastIdx lastNonComment semicolon =
  let cnt = hi - lo
  in
    if cnt <= 0 then ""
    else if cnt == 1 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
    else if cnt == 2 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 1))) (lo + 1) lastIdx lastNonComment semicolon
    else if cnt == 3 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 1))) (lo + 1) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 2))) (lo + 2) lastIdx lastNonComment semicolon
    else if cnt == 4 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 1))) (lo + 1) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 2))) (lo + 2) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 3))) (lo + 3) lastIdx lastNonComment semicolon
    else if cnt == 5 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 1))) (lo + 1) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 2))) (lo + 2) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 3))) (lo + 3) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 4))) (lo + 4) lastIdx lastNonComment semicolon
    else if cnt == 6 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 1))) (lo + 1) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 2))) (lo + 2) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 3))) (lo + 3) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 4))) (lo + 4) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 5))) (lo + 5) lastIdx lastNonComment semicolon
    else if cnt == 7 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 1))) (lo + 1) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 2))) (lo + 2) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 3))) (lo + 3) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 4))) (lo + 4) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 5))) (lo + 5) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 6))) (lo + 6) lastIdx lastNonComment semicolon
    else if cnt == 8 then
      formatNodePure (unsafePartial (Array.unsafeIndex nodes lo)) lo lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 1))) (lo + 1) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 2))) (lo + 2) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 3))) (lo + 3) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 4))) (lo + 4) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 5))) (lo + 5) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 6))) (lo + 6) lastIdx lastNonComment semicolon
        <> formatNodePure (unsafePartial (Array.unsafeIndex nodes (lo + 7))) (lo + 7) lastIdx lastNonComment semicolon
    else
      let mid = (lo + hi) `zshr` 1
      in
        formatNodesPure nodes lo mid lastIdx lastNonComment semicolon
          <> formatNodesPure nodes mid hi lastIdx lastNonComment semicolon

formatNodePure :: Node -> Int -> Int -> Int -> Boolean -> String
formatNodePure node i lastIdx lastNonComment semicolon =
  case node of
    NodeDecl prop val imp before between rawImp rawVal rf _ _ ->
      let
        semi =
          if lastNonComment /= i || semicolon then true
          else if i < lastIdx then isCustomPropertyDecl prop before rf
          else false
        v = case rawVal of
          Nothing -> val
          Just (RawValue rvVal rvRaw) -> if rvVal == val then rvRaw else val
      in
        if imp then
          let impStr = if hasFlag rf bitImportant && rawImp /= "" then rawImp else " !important"
          in if semi then before <> prop <> between <> v <> impStr <> ";"
             else before <> prop <> between <> v <> impStr
        else if semi then
          before <> prop <> between <> v <> ";"
        else
          before <> prop <> between <> v
    NodeRule rSel rNodes rBef rBet rAft rSemi rOwn rRawSel rf _ _ ->
      let
        sel = case rRawSel of
          Nothing -> rSel
          Just (RawValue rvVal rvRaw) -> if rvVal == rSel then rvRaw else rSel
        ownS = if hasFlag rf bitOwnSemicolon then rOwn else ""
      in
        rBef <> sel <> rBet <> "{" <> formatChildNodes rNodes rSemi <> rAft <> "}" <> ownS
    NodeAtRule aName aParams aNodes aBef aBet aAfterName aAft aSemi aRawParams rf _ _ ->
      let
        params =
          if aParams /= "" then
            case aRawParams of
              Nothing -> aParams
              Just (RawValue rvVal rvRaw) -> if rvVal == aParams then rvRaw else aParams
          else ""
        afterName =
          if not (hasFlag rf bitAfterName) then
            if params /= "" then " " else ""
          else if aAfterName == "" && params /= "" && not (firstCharIsAtNameEnd params) then
            " "
          else
            aAfterName
      in
        case aNodes of
          Nothing ->
            let
              semi = if lastNonComment /= i || semicolon then true else i < lastIdx
              between = if hasFlag rf bitBetween then aBet else ""
              semiStr = if semi then ";" else ""
            in aBef <> "@" <> aName <> afterName <> params <> between <> semiStr
          Just children ->
            aBef <> "@" <> aName <> afterName <> params <> aBet <> "{"
              <> formatChildNodes children aSemi
              <> aAft <> "}"
    NodeComment cText cBef cLeft cRight _ _ _ ->
      cBef <> "/*" <> cLeft <> cText <> cRight <> "*/"

-- | Serialize a standalone `Node`.
stringifyNode :: Node -> String
stringifyNode node = ST.run do
  let
    nodes = [ node ]
    root = { nodes, after: "", semicolon: false, indent: "", rawFlags: 0, hasBOM: false, startOffset: 0, endOffset: 0 }
  out <- STArray.new
  cacheRef <- STRef.new (Nothing :: Maybe (RawCache _))
  emitBody root cacheRef out nodes true false 0 true
  arr <- STArray.unsafeFreeze out
  pure (SCommon.joinWith "" arr)

findLastNonComment :: Array Node -> Int -> Int
findLastNonComment nodes i
  | i <= 0 = 0
  | otherwise =
      case unsafePartial (Array.unsafeIndex nodes i) of
        NodeComment _ _ _ _ _ _ _ -> findLastNonComment nodes (i - 1)
        _ -> i

-- | Pure single-buffer serializer for clean leaf rules (children are NodeDecls with
-- | explicit before/between raws, length <= 12). Reads flat unboxed NodeDecl fields
-- | directly and mutates `acc` in-place via Perceus `with_append` in purust.
tryFormatCleanLeafRule
  :: String
  -> Array Node
  -> Int
  -> Int
  -> Boolean
  -> Int
  -> String
  -> String
  -> String
tryFormatCleanLeafRule acc nodes n lastIdx semicolon i afterStr ownS
  | i >= n = acc <> afterStr <> "}" <> ownS
  | otherwise =
      case unsafePartial (Array.unsafeIndex nodes i) of
        NodeDecl prop val imp before between rawImp rawVal rf _ _ ->
          if (rf .&. 3) /= 3 then ""
          else
            let
              v = case rawVal of
                Nothing -> val
                Just (RawValue rvVal rvRaw) -> if rvVal == val then rvRaw else val
              semi = i /= lastIdx || semicolon
              acc' =
                if imp then
                  let impStr = if hasFlag rf bitImportant && rawImp /= "" then rawImp else " !important"
                  in if semi then acc <> before <> prop <> between <> v <> impStr <> ";"
                     else acc <> before <> prop <> between <> v <> impStr
                else if semi then
                  acc <> before <> prop <> between <> v <> ";"
                else
                  acc <> before <> prop <> between <> v
            in tryFormatCleanLeafRule acc' nodes n lastIdx semicolon (i + 1) afterStr ownS
        _ -> ""

-- | Self-recursive `do`-headed body emitter using `ST.for` (O(depth) stack on all backends,
-- | unchecked slice iteration in purust, zero closures in gopurs) with in-place clean leaf-rule batching.
emitBody
  :: forall r
   . Root
  -> STRef r (Maybe (RawCache r))
  -> STArray r String
  -> Array Node
  -> Boolean
  -> Boolean
  -> Int
  -> Boolean
  -> ST r Unit
emitBody root cacheRef out nodes hasSemiFlag semiVal depth isRoot = do
  let n = Array.length nodes
  if n == 0 then pure unit
  else do
    let
      lastIdx = n - 1
      lastNonComment =
        case unsafePartial (Array.unsafeIndex nodes lastIdx) of
          NodeComment _ _ _ _ _ _ _ -> findLastNonComment nodes (lastIdx - 1)
          _ -> lastIdx
    semicolon <-
      if hasSemiFlag then pure semiVal
      else getCachedSemicolon root cacheRef
    ST.for 0 n \i -> do
      let
        child = unsafePartial (Array.unsafeIndex nodes i)
        baseSemi = lastNonComment /= i || semicolon
      case child of
        NodeRule rSel rNodes rBef rBet rAft rSemi rOwn rRawSel rf _ _ -> do
          let
            sel = case rRawSel of
              Nothing -> rSel
              Just (RawValue rvVal rvRaw) -> if rvVal == rSel then rvRaw else rSel
            cn = Array.length rNodes
            ownS = if hasFlag rf bitOwnSemicolon then rOwn else ""
          if cn > 0 && cn <= 12 && (rf .&. 15) == 15 then do
            let
              openChunk = rBef <> sel <> rBet <> "{"
              whole = tryFormatCleanLeafRule openChunk rNodes cn (cn - 1) rSemi 0 rAft ownS
            if whole /= "" then do
              _ <- STArray.push whole out
              pure unit
            else do
              _ <- STArray.push openChunk out
              emitBody root cacheRef out rNodes true rSemi (depth + 1) false
              _ <- STArray.push (rAft <> "}" <> ownS) out
              pure unit
          else do
            before <-
              if hasFlag rf bitBefore then pure rBef
              else if isRoot && i == 0 then pure ""
              else detectBeforeAfter root cacheRef true 3 depth
            between <-
              if hasFlag rf bitBetween then pure rBet
              else getCachedBeforeOpen root cacheRef
            _ <- STArray.push (before <> sel <> between <> "{") out
            if cn > 0 then do
              emitBody root cacheRef out rNodes (hasFlag rf bitSemicolon) rSemi (depth + 1) false
              afterStr <-
                if hasFlag rf bitAfter then pure rAft
                else detectBeforeAfter root cacheRef false 0 depth
              _ <- STArray.push (afterStr <> "}" <> ownS) out
              pure unit
            else do
              afterStr <-
                if hasFlag rf bitAfter then pure rAft
                else getCachedEmptyBody root cacheRef
              _ <- STArray.push (afterStr <> "}" <> ownS) out
              pure unit
        NodeDecl prop val imp dBef dBet rawImp rawVal rf _ _ -> do
          let
            semi =
              if baseSemi then true
              else if i < lastIdx then isCustomPropertyDecl prop dBef rf
              else false
            v = case rawVal of
              Nothing -> val
              Just (RawValue rvVal rvRaw) -> if rvVal == val then rvRaw else val
          before <-
            if hasFlag rf bitBefore then pure dBef
            else if isRoot && i == 0 then pure ""
            else detectBeforeAfter root cacheRef true 1 depth
          between <-
            if hasFlag rf bitBetween then pure dBet
            else getCachedColon root cacheRef
          let
            chunk =
              if imp then
                let impStr = if hasFlag rf bitImportant && rawImp /= "" then rawImp else " !important"
                in if semi then before <> prop <> between <> v <> impStr <> ";"
                   else before <> prop <> between <> v <> impStr
              else if semi then
                before <> prop <> between <> v <> ";"
              else
                before <> prop <> between <> v
          _ <- STArray.push chunk out
          pure unit
        NodeAtRule aName aParams aNodes aBef aBet aAfterName aAft aSemi aRawParams rf _ _ -> do
          before <-
            if hasFlag rf bitBefore then pure aBef
            else if isRoot && i == 0 then pure ""
            else detectBeforeAfter root cacheRef true 3 depth
          let
            params =
              if aParams /= "" then
                case aRawParams of
                  Nothing -> aParams
                  Just (RawValue rvVal rvRaw) -> if rvVal == aParams then rvRaw else aParams
              else ""
            afterName =
              if not (hasFlag rf bitAfterName) then
                if params /= "" then " " else ""
              else if aAfterName == "" && params /= "" && not (firstCharIsAtNameEnd params) then
                " "
              else
                aAfterName
          case aNodes of
            Nothing -> do
              let
                semi = if baseSemi then true else i < lastIdx
                between = if hasFlag rf bitBetween then aBet else ""
                semiStr = if semi then ";" else ""
              _ <- STArray.push (before <> "@" <> aName <> afterName <> params <> between <> semiStr) out
              pure unit
            Just children -> do
              between <-
                if hasFlag rf bitBetween then pure aBet
                else getCachedBeforeOpen root cacheRef
              _ <- STArray.push (before <> "@" <> aName <> afterName <> params <> between <> "{") out
              if Array.length children > 0 then do
                emitBody root cacheRef out children (hasFlag rf bitSemicolon) aSemi (depth + 1) false
                afterStr <-
                  if hasFlag rf bitAfter then pure aAft
                  else detectBeforeAfter root cacheRef false 0 depth
                _ <- STArray.push (afterStr <> "}") out
                pure unit
              else do
                afterStr <-
                  if hasFlag rf bitAfter then pure aAft
                  else getCachedEmptyBody root cacheRef
                _ <- STArray.push (afterStr <> "}") out
                pure unit
        NodeComment cText cBef cLeft cRight rf _ _ -> do
          before <-
            if hasFlag rf bitBefore then pure cBef
            else if isRoot && i == 0 then pure ""
            else detectBeforeAfter root cacheRef true 2 depth
          left <-
            if hasFlag rf bitLeft then pure cLeft
            else getCachedCommentLeft root cacheRef
          right <-
            if hasFlag rf bitRight then pure cRight
            else getCachedCommentRight root cacheRef
          _ <- STArray.push (before <> "/*" <> left <> cText <> right <> "*/") out
          pure unit

firstCharIsAtNameEnd :: String -> Boolean
firstCharIsAtNameEnd s =
  case SCU.charAt 0 s of
    Nothing -> false
    Just ch -> isAtNameEndByte (fromEnum ch)

-- ============================================================================
-- PostCSS Convention Detection (`rawCache`) for synthesized / raw-less nodes
-- ============================================================================

-- nodeKind: 1=decl, 2=comment, 3=rule/atrule, 0=close
detectBeforeAfter :: forall r. Root -> STRef r (Maybe (RawCache r)) -> Boolean -> Int -> Int -> ST r String
detectBeforeAfter root cacheRef isBefore nodeKind depth = do
  base <-
    if nodeKind == 1 then getCachedBeforeDecl root cacheRef
    else if nodeKind == 2 then getCachedBeforeComment root cacheRef
    else if isBefore then getCachedBeforeRule root cacheRef
    else getCachedBeforeClose root cacheRef
  if SCU.contains (Pattern "\n") base then do
    ind <- getCachedIndent root cacheRef
    if ind == "" || depth <= 0 then pure base
    else pure (base <> repeatStr ind depth)
  else
    pure base

repeatStr :: String -> Int -> String
repeatStr s n
  | n <= 0 = ""
  | n == 1 = s
  | otherwise = SCommon.joinWith "" (Array.replicate n s)

getCachedBeforeClose :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedBeforeClose root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.beforeClose
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirst root findBeforeClose of
          Just raw -> stripNonSpace (trimTrailingNonNewline raw)
          Nothing -> "\n"
      _ <- STRef.write (Just v) cache.beforeClose
      pure v
  where
  findBeforeClose = case _ of
    NodeRule _ ns _ _ aft _ _ _ rf _ _ | Array.length ns > 0 && hasFlag rf bitAfter -> Just aft
    NodeAtRule _ _ (Just ns) _ _ _ aft _ _ rf _ _ | Array.length ns > 0 && hasFlag rf bitAfter -> Just aft
    _ -> Nothing

getCachedBeforeComment :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedBeforeComment root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.beforeComment
  case m of
    Just v -> pure v
    Nothing -> do
      v <- case walkFindFirst root findCommentBefore of
        Just raw -> pure (stripNonSpace (trimTrailingNonNewline raw))
        Nothing -> getCachedBeforeDecl root cacheRef
      _ <- STRef.write (Just v) cache.beforeComment
      pure v
  where
  findCommentBefore = case _ of
    NodeComment _ bef _ _ rf _ _ | hasFlag rf bitBefore -> Just bef
    _ -> Nothing

getCachedBeforeDecl :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedBeforeDecl root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.beforeDecl
  case m of
    Just v -> pure v
    Nothing -> do
      v <- case walkFindFirst root findDeclBefore of
        Just raw -> pure (stripNonSpace (trimTrailingNonNewline raw))
        Nothing -> getCachedBeforeRule root cacheRef
      _ <- STRef.write (Just v) cache.beforeDecl
      pure v
  where
  findDeclBefore = case _ of
    NodeDecl _ _ _ bef _ _ _ rf _ _ | hasFlag rf bitBefore -> Just bef
    _ -> Nothing

getCachedBeforeRule :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedBeforeRule root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.beforeRule
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirstWithPos root findRuleBefore of
          Just raw -> stripNonSpace (trimTrailingNonNewline raw)
          Nothing -> "\n"
      _ <- STRef.write (Just v) cache.beforeRule
      pure v
  where
  findRuleBefore isFirstInRoot = case _ of
    NodeRule _ _ bef _ _ _ _ _ rf _ _ | not isFirstInRoot && hasFlag rf bitBefore -> Just bef
    NodeAtRule _ _ (Just _) bef _ _ _ _ _ rf _ _ | not isFirstInRoot && hasFlag rf bitBefore -> Just bef
    _ -> Nothing

getCachedBeforeOpen :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedBeforeOpen root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.beforeOpen
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirst root findOpen of
          Just raw -> raw
          Nothing -> " "
      _ <- STRef.write (Just v) cache.beforeOpen
      pure v
  where
  findOpen = case _ of
    NodeRule _ _ _ bet _ _ _ _ rf _ _ | hasFlag rf bitBetween -> Just bet
    NodeAtRule _ _ _ _ bet _ _ _ _ rf _ _ | hasFlag rf bitBetween -> Just bet
    _ -> Nothing

getCachedColon :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedColon root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.colon
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirst root findColon of
          Just raw -> keepSpaceAndColon raw
          Nothing -> ": "
      _ <- STRef.write (Just v) cache.colon
      pure v
  where
  findColon = case _ of
    NodeDecl _ _ _ _ bet _ _ rf _ _ | hasFlag rf bitBetween -> Just bet
    _ -> Nothing

keepSpaceAndColon :: String -> String
keepSpaceAndColon s =
  let
    src = fromString s
    bytes = src.bytes
    len = src.len
  in
    ST.run do
      parts <- STArray.new
      goKeepSpaceColon src bytes len parts 0
      arr <- STArray.unsafeFreeze parts
      pure (SCommon.joinWith "" arr)

goKeepSpaceColon :: forall r. Source -> Array Int -> Int -> STArray r String -> Int -> ST r Unit
goKeepSpaceColon src bytes len parts i =
  if i >= len then pure unit
  else do
    let b = byteAt bytes i
    if b == 58 then do
      _ <- STArray.push ":" parts
      goKeepSpaceColon src bytes len parts (i + 1)
    else do
      let w = jsWhitespaceWidth bytes i len
      if w > 0 then do
        _ <- STArray.push (sliceSpan src i (i + w)) parts
        goKeepSpaceColon src bytes len parts (i + w)
      else
        goKeepSpaceColon src bytes len parts (min len (i + utf8CharWidth b))

getCachedEmptyBody :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedEmptyBody root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.emptyBody
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirst root findEmpty of
          Just raw -> raw
          Nothing -> ""
      _ <- STRef.write (Just v) cache.emptyBody
      pure v
  where
  findEmpty = case _ of
    NodeRule _ ns _ _ aft _ _ _ rf _ _ | Array.length ns == 0 && hasFlag rf bitAfter -> Just aft
    NodeAtRule _ _ (Just ns) _ _ _ aft _ _ rf _ _ | Array.length ns == 0 && hasFlag rf bitAfter -> Just aft
    _ -> Nothing

getCachedCommentLeft :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedCommentLeft root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.commentLeft
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirst root findLeft of
          Just raw -> raw
          Nothing -> " "
      _ <- STRef.write (Just v) cache.commentLeft
      pure v
  where
  findLeft = case _ of
    NodeComment _ _ left _ rf _ _ | hasFlag rf bitLeft -> Just left
    _ -> Nothing

getCachedCommentRight :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedCommentRight root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.commentRight
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirst root findRight of
          Just raw -> raw
          Nothing -> " "
      _ <- STRef.write (Just v) cache.commentRight
      pure v
  where
  findRight = case _ of
    NodeComment _ _ _ right rf _ _ | hasFlag rf bitRight -> Just right
    _ -> Nothing

getCachedIndent :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r String
getCachedIndent root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.indent
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v =
          if hasFlag root.rawFlags bitIndent && root.indent /= "" then root.indent
          else case findIndentInRoot root.nodes of
            Just raw -> raw
            Nothing -> "    "
      _ <- STRef.write (Just v) cache.indent
      pure v

findIndentInRoot :: Array Node -> Maybe String
findIndentInRoot topNodes = goTop 0
  where
  n = Array.length topNodes
  goTop i
    | i >= n = Nothing
    | otherwise =
        case unsafePartial (Array.unsafeIndex topNodes i) of
          NodeRule _ ns _ _ _ _ _ _ _ _ _ ->
            case findFirstBefore ns 0 of
              Just b -> Just (extractIndent b)
              Nothing -> goTop (i + 1)
          NodeAtRule _ _ (Just ns) _ _ _ _ _ _ _ _ _ ->
            case findFirstBefore ns 0 of
              Just b -> Just (extractIndent b)
              Nothing -> goTop (i + 1)
          _ -> goTop (i + 1)

  findFirstBefore ns j
    | j >= Array.length ns = Nothing
    | otherwise =
        case unsafePartial (Array.unsafeIndex ns j) of
          NodeDecl _ _ _ bef _ _ _ rf _ _ | hasFlag rf bitBefore -> Just bef
          NodeRule _ _ bef _ _ _ _ _ rf _ _ | hasFlag rf bitBefore -> Just bef
          NodeAtRule _ _ _ bef _ _ _ _ _ rf _ _ | hasFlag rf bitBefore -> Just bef
          NodeComment _ bef _ _ rf _ _ | hasFlag rf bitBefore -> Just bef
          _ -> findFirstBefore ns (j + 1)

  extractIndent before =
    let
      parts = SCommon.split (Pattern "\n") before
      lastPart = case Array.last parts of
        Just p -> p
        Nothing -> ""
    in
      stripNonSpace lastPart

getCachedSemicolon :: forall r. Root -> STRef r (Maybe (RawCache r)) -> ST r Boolean
getCachedSemicolon root cacheRef = do
  cache <- getOrInitCache cacheRef
  m <- STRef.read cache.semicolon
  case m of
    Just v -> pure v
    Nothing -> do
      let
        v = case walkFindFirst root findSemi of
          Just b -> b
          Nothing -> false
      _ <- STRef.write (Just v) cache.semicolon
      pure v
  where
  findSemi = case _ of
    NodeRule _ ns _ _ _ sem _ _ rf _ _ ->
      case Array.last ns of
        Just (NodeDecl _ _ _ _ _ _ _ _ _ _) | hasFlag rf bitSemicolon -> Just sem
        _ -> Nothing
    NodeAtRule _ _ (Just ns) _ _ _ _ sem _ rf _ _ ->
      case Array.last ns of
        Just (NodeDecl _ _ _ _ _ _ _ _ _ _) | hasFlag rf bitSemicolon -> Just sem
        _ -> Nothing
    _ -> Nothing

walkFindFirst :: forall a. Root -> (Node -> Maybe a) -> Maybe a
walkFindFirst root f = goArr root.nodes 0
  where
  goArr arr i
    | i >= Array.length arr = Nothing
    | otherwise =
        let node = unsafePartial (Array.unsafeIndex arr i)
        in case f node of
          Just res -> Just res
          Nothing ->
            let
              sub = case node of
                NodeRule _ ns _ _ _ _ _ _ _ _ _ -> goArr ns 0
                NodeAtRule _ _ (Just ns) _ _ _ _ _ _ _ _ _ -> goArr ns 0
                _ -> Nothing
            in case sub of
              Just res -> Just res
              Nothing -> goArr arr (i + 1)

walkFindFirstWithPos :: forall a. Root -> (Boolean -> Node -> Maybe a) -> Maybe a
walkFindFirstWithPos root f = goArr true root.nodes 0
  where
  goArr isRoot arr i
    | i >= Array.length arr = Nothing
    | otherwise =
        let node = unsafePartial (Array.unsafeIndex arr i)
        in case f (isRoot && i == 0) node of
          Just res -> Just res
          Nothing ->
            let
              sub = case node of
                NodeRule _ ns _ _ _ _ _ _ _ _ _ -> goArr false ns 0
                NodeAtRule _ _ (Just ns) _ _ _ _ _ _ _ _ _ -> goArr false ns 0
                _ -> Nothing
            in case sub of
              Just res -> Just res
              Nothing -> goArr isRoot arr (i + 1)
