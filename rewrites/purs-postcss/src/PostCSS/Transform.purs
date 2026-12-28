module PostCSS.Transform
  ( AstStats
  , BenchTransformResult
  , emptyStats
  , walkStats
  , stripComments
  , normalizeImportant
  , vendorPrefix
  , resolveCustomProps
  , minifyWhitespace
  , benchTransform
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Int.Bits ((.&.), (.|.))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Data.String.Common as SCommon
import Data.String.Pattern (Pattern(..))
import Partial.Unsafe (unsafePartial)
import PostCSS.Ast
  ( Node(..)
  , Root
  , bitAfter
  , bitBefore
  , bitBetween
  , bitImportant
  , bitSemicolon
  , clearFlag
  , hasFlag
  , setFlag
  )

type AstStats =
  { nodes :: Int
  , rules :: Int
  , atRules :: Int
  , decls :: Int
  , importantDecls :: Int
  , comments :: Int
  }

emptyStats :: AstStats
emptyStats =
  { nodes: 0
  , rules: 0
  , atRules: 0
  , decls: 0
  , importantDecls: 0
  , comments: 0
  }

-- | Walk the full AST counting all node kinds.
walkStats :: Root -> AstStats
walkStats root = ST.run do
  rulesRef <- STRef.new 0
  atRulesRef <- STRef.new 0
  declsRef <- STRef.new 0
  impRef <- STRef.new 0
  commentsRef <- STRef.new 0
  walkNodes root.nodes rulesRef atRulesRef declsRef impRef commentsRef
  rules <- STRef.read rulesRef
  atRules <- STRef.read atRulesRef
  decls <- STRef.read declsRef
  importantDecls <- STRef.read impRef
  comments <- STRef.read commentsRef
  pure
    { nodes: rules + atRules + decls + comments
    , rules
    , atRules
    , decls
    , importantDecls
    , comments
    }
  where
  walkNodes :: forall r. Array Node -> STRef r Int -> STRef r Int -> STRef r Int -> STRef r Int -> STRef r Int -> ST r Unit
  walkNodes arr rRef aRef dRef iRef cRef =
    ST.for 0 (Array.length arr) \idx ->
      case unsafePartial (Array.unsafeIndex arr idx) of
        NodeRule _ ns _ _ _ _ _ _ _ _ _ -> do
          _ <- STRef.modify (_ + 1) rRef
          walkNodes ns rRef aRef dRef iRef cRef
        NodeAtRule _ _ mNs _ _ _ _ _ _ _ _ _ -> do
          _ <- STRef.modify (_ + 1) aRef
          case mNs of
            Just ns -> walkNodes ns rRef aRef dRef iRef cRef
            Nothing -> pure unit
        NodeDecl _ _ imp _ _ _ _ _ _ _ -> do
          _ <- STRef.modify (_ + 1) dRef
          if imp then do
            _ <- STRef.modify (_ + 1) iRef
            pure unit
          else pure unit
        NodeComment _ _ _ _ _ _ _ -> do
          _ <- STRef.modify (_ + 1) cRef
          pure unit

setNodeBefore :: Maybe String -> Node -> Node
setNodeBefore mBefore node = case mBefore of
  Just b -> case node of
    NodeRule sel ns _ bet aft sem own rawSel rf s e -> NodeRule sel ns b bet aft sem own rawSel (setFlag rf bitBefore) s e
    NodeAtRule nm pr mNs _ bet aftNm aft sem rawPr rf s e -> NodeAtRule nm pr mNs b bet aftNm aft sem rawPr (setFlag rf bitBefore) s e
    NodeDecl p v imp _ bet rawImp rawV rf s e -> NodeDecl p v imp b bet rawImp rawV (setFlag rf bitBefore) s e
    NodeComment txt _ l r rf s e -> NodeComment txt b l r (setFlag rf bitBefore) s e
  Nothing -> case node of
    NodeRule sel ns _ bet aft sem own rawSel rf s e -> NodeRule sel ns "" bet aft sem own rawSel (clearFlag rf bitBefore) s e
    NodeAtRule nm pr mNs _ bet aftNm aft sem rawPr rf s e -> NodeAtRule nm pr mNs "" bet aftNm aft sem rawPr (clearFlag rf bitBefore) s e
    NodeDecl p v imp _ bet rawImp rawV rf s e -> NodeDecl p v imp "" bet rawImp rawV (clearFlag rf bitBefore) s e
    NodeComment txt _ l r rf s e -> NodeComment txt "" l r (clearFlag rf bitBefore) s e

-- | Mirrors PostCSS `Root.prototype.removeChild`: when leading child(ren) of Root are removed,
-- | the new first child inherits the original first child's `raws.before`.
applyRootFirstBefore :: Array Node -> Array Node -> Array Node
applyRootFirstBefore origNodes newNodes =
  case Array.index origNodes 0 of
    Just (NodeComment _ bef _ _ rf _ _) ->
      case Array.index newNodes 0 of
        Just firstNew ->
          let origBefore = if hasFlag rf bitBefore then Just bef else Nothing
          in ST.run do
            arr <- STArray.thaw newNodes
            _ <- STArray.poke 0 (setNodeBefore origBefore firstNew) arr
            STArray.unsafeFreeze arr
        Nothing -> newNodes
    _ -> newNodes

-- | Remove all Comment nodes recursively (mirrors `root.walkComments(c => c.remove())`).
stripComments :: Root -> Root
stripComments root = root { nodes = applyRootFirstBefore root.nodes (stripNodes root.nodes) }
  where
  stripNodes :: Array Node -> Array Node
  stripNodes arr = ST.run do
    let n = Array.length arr
    out <- STArray.new
    ST.for 0 n \i ->
      case unsafePartial (Array.unsafeIndex arr i) of
        NodeComment _ _ _ _ _ _ _ -> pure unit
        NodeRule sel ns bef bet aft sem own rawSel rf s e -> do
          _ <- STArray.push (NodeRule sel (stripNodes ns) bef bet aft sem own rawSel rf s e) out
          pure unit
        NodeAtRule nm pr mNs bef bet aftNm aft sem rawPr rf s e ->
          case mNs of
            Nothing -> do
              _ <- STArray.push (NodeAtRule nm pr Nothing bef bet aftNm aft sem rawPr rf s e) out
              pure unit
            Just ns -> do
              _ <- STArray.push (NodeAtRule nm pr (Just (stripNodes ns)) bef bet aftNm aft sem rawPr rf s e) out
              pure unit
        other -> do
          _ <- STArray.push other out
          pure unit
    STArray.unsafeFreeze out

-- | Normalize `!important` raws on all important declarations to `" !important"`.
normalizeImportant :: Root -> Root
normalizeImportant root = root { nodes = normNodes root.nodes }
  where
  normNodes :: Array Node -> Array Node
  normNodes arr = ST.run do
    let n = Array.length arr
    out <- STArray.new
    ST.for 0 n \i ->
      case unsafePartial (Array.unsafeIndex arr i) of
        NodeDecl p v imp bef bet rawImp rawV rf s e ->
          if imp then do
            _ <- STArray.push (NodeDecl p v true bef bet " !important" rawV (setFlag rf bitImportant) s e) out
            pure unit
          else do
            _ <- STArray.push (NodeDecl p v false bef bet rawImp rawV rf s e) out
            pure unit
        NodeRule sel ns bef bet aft sem own rawSel rf s e -> do
          _ <- STArray.push (NodeRule sel (normNodes ns) bef bet aft sem own rawSel rf s e) out
          pure unit
        NodeAtRule nm pr mNs bef bet aftNm aft sem rawPr rf s e ->
          case mNs of
            Nothing -> do
              _ <- STArray.push (NodeAtRule nm pr Nothing bef bet aftNm aft sem rawPr rf s e) out
              pure unit
            Just ns -> do
              _ <- STArray.push (NodeAtRule nm pr (Just (normNodes ns)) bef bet aftNm aft sem rawPr rf s e) out
              pure unit
        other -> do
          _ <- STArray.push other out
          pure unit
    STArray.unsafeFreeze out

-- | Bitmask of existing `-webkit-` prefixed properties in a container:
-- | bit 0 = checked (1), bit 1 = user-select (2), bit 2 = backdrop-filter (4), bit 3 = appearance (8).
scanWebkitMask :: Array Node -> Int -> Int -> Int -> Int
scanWebkitMask arr n i mask
  | i >= n = mask
  | otherwise =
      case unsafePartial (Array.unsafeIndex arr i) of
        NodeDecl p _ _ _ _ _ _ _ _ _ ->
          let
            mask' = case p of
              "-webkit-user-select" -> mask .|. 2
              "-webkit-backdrop-filter" -> mask .|. 4
              "-webkit-appearance" -> mask .|. 8
              _ -> mask
          in scanWebkitMask arr n (i + 1) mask'
        _ -> scanWebkitMask arr n (i + 1) mask

-- | Return 2 for `user-select`, 4 for `backdrop-filter`, 8 for `appearance`, 0 otherwise.
webkitPropBit :: String -> Int
webkitPropBit = case _ of
  "user-select" -> 2
  "backdrop-filter" -> 4
  "appearance" -> 8
  _ -> 0

webkitPropName :: Int -> String
webkitPropName bit =
  if bit == 2 then "-webkit-user-select"
  else if bit == 4 then "-webkit-backdrop-filter"
  else "-webkit-appearance"

-- | Autoprefixer-style plugin: inserts `-webkit-<prop>` immediately before
-- | `user-select`, `backdrop-filter`, and `appearance` declarations if not already present.
vendorPrefix :: Root -> Root
vendorPrefix root = root { nodes = prefixNodes root.nodes }
  where
  prefixNodes :: Array Node -> Array Node
  prefixNodes arr = ST.run do
    let
      n = Array.length arr
      initMask = scanWebkitMask arr n 0 1
    out <- STArray.new
    go arr n out 0 initMask
    STArray.unsafeFreeze out

  go :: forall r. Array Node -> Int -> STArray r Node -> Int -> Int -> ST r Unit
  go arr n out i mask =
    if i >= n then pure unit
    else
      case unsafePartial (Array.unsafeIndex arr i) of
        node@(NodeDecl p v imp bef bet rawImp rawV rf s e) -> do
          let bit = webkitPropBit p
          mask' <-
            if bit /= 0 && (mask .&. bit) == 0 then do
              _ <- STArray.push (NodeDecl (webkitPropName bit) v imp bef bet rawImp rawV rf s e) out
              pure (mask .|. bit)
            else
              pure mask
          _ <- STArray.push node out
          go arr n out (i + 1) mask'
        NodeRule sel ns bef bet aft sem own rawSel rf s e -> do
          _ <- STArray.push (NodeRule sel (prefixNodes ns) bef bet aft sem own rawSel rf s e) out
          go arr n out (i + 1) mask
        NodeAtRule nm pr mNs bef bet aftNm aft sem rawPr rf s e -> do
          case mNs of
            Nothing -> do
              _ <- STArray.push (NodeAtRule nm pr Nothing bef bet aftNm aft sem rawPr rf s e) out
              pure unit
            Just ns -> do
              _ <- STArray.push (NodeAtRule nm pr (Just (prefixNodes ns)) bef bet aftNm aft sem rawPr rf s e) out
              pure unit
          go arr n out (i + 1) mask
        other -> do
          _ <- STArray.push other out
          go arr n out (i + 1) mask

-- | Collect `:root` custom properties (`--*`) and substitute simple `var(--name)` references.
resolveCustomProps :: Root -> Root
resolveCustomProps root =
  let
    vars = collectRootVars root.nodes Map.empty
  in
    if Map.isEmpty vars then root
    else root { nodes = replaceInNodes vars root.nodes }
  where
  collectRootVars :: Array Node -> Map String String -> Map String String
  collectRootVars nodes acc0 = ST.run do
    ref <- STRef.new acc0
    ST.for 0 (Array.length nodes) \i ->
      case unsafePartial (Array.unsafeIndex nodes i) of
        NodeRule sel ns _ _ _ _ _ _ _ _ _ | SCommon.trim sel == ":root" ->
          ST.for 0 (Array.length ns) \j ->
            case unsafePartial (Array.unsafeIndex ns j) of
              NodeDecl p v _ _ _ _ _ _ _ _ | SCU.take 2 p == "--" -> do
                _ <- STRef.modify (Map.insert p (SCommon.trim v)) ref
                pure unit
              _ -> pure unit
        _ -> pure unit
    STRef.read ref

  replaceInNodes :: Map String String -> Array Node -> Array Node
  replaceInNodes vars arr = ST.run do
    out <- STArray.new
    ST.for 0 (Array.length arr) \i ->
      case unsafePartial (Array.unsafeIndex arr i) of
        node@(NodeDecl p v imp bef bet rawImp _ rf s e) ->
          if SCU.contains (Pattern "var(") v then
            let newVal = substituteVars vars v
            in if newVal /= v then do
                 _ <- STArray.push (NodeDecl p newVal imp bef bet rawImp Nothing rf s e) out
                 pure unit
               else do
                 _ <- STArray.push node out
                 pure unit
          else do
            _ <- STArray.push node out
            pure unit
        NodeRule sel ns bef bet aft sem own rawSel rf s e -> do
          _ <- STArray.push (NodeRule sel (replaceInNodes vars ns) bef bet aft sem own rawSel rf s e) out
          pure unit
        NodeAtRule nm pr mNs bef bet aftNm aft sem rawPr rf s e ->
          case mNs of
            Nothing -> do
              _ <- STArray.push (NodeAtRule nm pr Nothing bef bet aftNm aft sem rawPr rf s e) out
              pure unit
            Just ns -> do
              _ <- STArray.push (NodeAtRule nm pr (Just (replaceInNodes vars ns)) bef bet aftNm aft sem rawPr rf s e) out
              pure unit
        other -> do
          _ <- STArray.push other out
          pure unit
    STArray.unsafeFreeze out

substituteVars :: Map String String -> String -> String
substituteVars vars val = go 0 []
  where
  patVar = Pattern "var("
  patClose = Pattern ")"
  len = SCU.length val
  go pos acc =
    case SCU.indexOf' patVar pos val of
      Nothing ->
        if Array.length acc == 0 then val
        else SCommon.joinWith "" (Array.snoc acc (SCU.slice pos len val))
      Just idx ->
        case SCU.indexOf' patClose (idx + 4) val of
          Nothing ->
            if Array.length acc == 0 then val
            else SCommon.joinWith "" (Array.snoc acc (SCU.slice pos len val))
          Just closeIdx ->
            let
              inner = SCommon.trim (SCU.slice (idx + 4) closeIdx val)
              replacement = case Map.lookup inner vars of
                Just v -> v
                Nothing -> SCU.slice idx (closeIdx + 1) val
              prefix = SCU.slice pos idx val
              acc' = Array.snoc (Array.snoc acc prefix) replacement
            in
              go (closeIdx + 1) acc'

-- | Compact whitespace raws across the AST (cssnano-style minifier pass).
minifyWhitespace :: Root -> Root
minifyWhitespace root =
  { nodes: minNodes root.nodes
  , after: ""
  , semicolon: false
  , indent: ""
  , rawFlags: setFlag (setFlag root.rawFlags bitAfter) bitSemicolon
  , hasBOM: root.hasBOM
  , startOffset: root.startOffset
  , endOffset: root.endOffset
  }
  where
  minNodes :: Array Node -> Array Node
  minNodes arr = ST.run do
    out <- STArray.new
    ST.for 0 (Array.length arr) \i ->
      case unsafePartial (Array.unsafeIndex arr i) of
        NodeComment _ _ _ _ _ _ _ -> pure unit
        NodeDecl p v imp _ _ _ rawV rf s e -> do
          let rf' = setFlag (setFlag (if imp then setFlag rf bitImportant else rf) bitBefore) bitBetween
          _ <- STArray.push (NodeDecl p v imp "" ":" "!important" rawV rf' s e) out
          pure unit
        NodeRule sel ns _ _ _ _ own rawSel rf s e -> do
          let rf' = setFlag (setFlag (setFlag (setFlag rf bitBefore) bitBetween) bitAfter) bitSemicolon
          _ <- STArray.push (NodeRule sel (minNodes ns) "" "" "" false own rawSel rf' s e) out
          pure unit
        NodeAtRule nm pr mNs _ _ aftNm _ _ rawPr rf s e ->
          case mNs of
            Nothing -> do
              let rf' = setFlag (setFlag rf bitBefore) bitBetween
              _ <- STArray.push (NodeAtRule nm pr Nothing "" "" aftNm "" false rawPr rf' s e) out
              pure unit
            Just ns -> do
              let rf' = setFlag (setFlag (setFlag (setFlag rf bitBefore) bitBetween) bitAfter) bitSemicolon
              _ <- STArray.push (NodeAtRule nm pr (Just (minNodes ns)) "" "" aftNm "" false rawPr rf' s e) out
              pure unit
    STArray.unsafeFreeze out

type BenchTransformResult =
  { root :: Root
  , rules :: Int
  , atRules :: Int
  , decls :: Int
  , importantDecls :: Int
  , commentsRemoved :: Int
  , prefixedAdded :: Int
  }

type BenchCounters r =
  { rules :: STRef r Int
  , atRules :: STRef r Int
  , decls :: STRef r Int
  , imp :: STRef r Int
  , comments :: STRef r Int
  , prefixed :: STRef r Int
  }

addRef :: forall r. Int -> STRef r Int -> ST r Unit
addRef delta ref = do
  if delta == 0 then pure unit
  else do
    _ <- STRef.modify (_ + delta) ref
    pure unit

-- | Combined single-pass copy-on-write benchmark transform matching `js-postcss/bench.mjs` 100%:
-- | Unchanged containers (no comments, no custom rawImportant, no prefixable decls, no changed
-- | children) are returned in-place with zero array/node allocations.
benchTransform :: Root -> BenchTransformResult
benchTransform root = ST.run do
  rulesRef <- STRef.new 0
  atRulesRef <- STRef.new 0
  declsRef <- STRef.new 0
  impRef <- STRef.new 0
  commentsRef <- STRef.new 0
  prefixedRef <- STRef.new 0
  let
    cs =
      { rules: rulesRef
      , atRules: atRulesRef
      , decls: declsRef
      , imp: impRef
      , comments: commentsRef
      , prefixed: prefixedRef
      }
  mNodes <- transformArrCow cs root.nodes 0
  let
    finalNodes = case mNodes of
      Nothing -> root.nodes
      Just ns -> applyRootFirstBefore root.nodes ns
  rules <- STRef.read rulesRef
  atRules <- STRef.read atRulesRef
  decls <- STRef.read declsRef
  importantDecls <- STRef.read impRef
  commentsRemoved <- STRef.read commentsRef
  prefixedAdded <- STRef.read prefixedRef
  pure
    { root: root { nodes = finalNodes }
    , rules
    , atRules
    , decls
    , importantDecls
    , commentsRemoved
    , prefixedAdded
    }

-- | Pure fast check for clean leaf containers (only unmodified NodeDecls, no comments,
-- | no child rules/at-rules, no custom rawImportant, no missing webkit prefixes).
-- | Returns:
-- |   - `>= 0`: clean leaf with `impCount` important declarations (decls count == n)
-- |   - `-1`: contains nested `NodeRule` / `NodeAtRule` (caller skips `transformDirtyLeaf`)
-- |   - `-2`: dirty leaf (comment or custom rawImportant), webkit mask not computed
-- |   - `<= -3`: dirty leaf, webkit mask already computed as `(-res) - 3` (avoids re-scanning!)
checkCleanLeafDecls :: Array Node -> Int -> Int -> Int -> Int -> Int
checkCleanLeafDecls arr n i impAcc prefMask
  | i >= n = impAcc
  | otherwise =
      case unsafePartial (Array.unsafeIndex arr i) of
        NodeDecl p _ imp _ _ _ _ rf _ _ ->
          if imp && hasFlag rf bitImportant then -2
          else
            let pBit = webkitPropBit p
            in
              if pBit == 0 then
                checkCleanLeafDecls arr n (i + 1) (if imp then impAcc + 1 else impAcc) prefMask
              else
                let mask1 = if (prefMask .&. 1) == 0 then scanWebkitMask arr n 0 1 else prefMask
                in
                  if (mask1 .&. pBit) == 0 then negate (mask1 + 3)
                  else checkCleanLeafDecls arr n (i + 1) (if imp then impAcc + 1 else impAcc) mask1
        NodeComment _ _ _ _ _ _ _ -> -2
        _ -> -1

withRuleNodes :: Node -> Array Node -> Node
withRuleNodes node ns' = case node of
  NodeRule sel _ bef bet aft sem own rawSel rf s e -> NodeRule sel ns' bef bet aft sem own rawSel rf s e
  other -> other

withAtRuleNodes :: Node -> Array Node -> Node
withAtRuleNodes node ns' = case node of
  NodeAtRule nm pr _ bef bet aftNm aft sem rawPr rf s e -> NodeAtRule nm pr (Just ns') bef bet aftNm aft sem rawPr rf s e
  other -> other

mkPrefixedDecl :: Node -> String -> Boolean -> Node
mkPrefixedDecl node newProp clearImp = case node of
  NodeDecl _ v imp bef bet rawImp rawV rf s e ->
    if clearImp then NodeDecl newProp v imp bef bet "" rawV (clearFlag rf bitImportant) s e
    else NodeDecl newProp v imp bef bet rawImp rawV rf s e
  other -> other

clearDeclImportant :: Node -> Node
clearDeclImportant node = case node of
  NodeDecl p v imp bef bet _ rawV rf s e -> NodeDecl p v imp bef bet "" rawV (clearFlag rf bitImportant) s e
  other -> other

-- | Non-recursive stack-owned fast path for dirty leaf containers (decls + comments only;
-- | `out` is unconditionally frozen so purust promotes it to stack-owned `Vec<Rc<Node>>`,
-- | eliminating all `Data_Array_ST_push_ref_now` Mutex locks for prefixed/commented rules!).
-- | Returns `Nothing` if a nested `NodeRule`/`NodeAtRule` is encountered (caller falls back
-- | to general `transformArrCow`).
transformDirtyLeaf :: forall r. BenchCounters r -> Array Node -> Int -> Int -> ST r (Maybe (Array Node))
transformDirtyLeaf cs arr n initMask = do
  out <- STArray.new
  nestedRef <- STRef.new false
  dRef <- STRef.new 0
  iRef <- STRef.new 0
  cRef <- STRef.new 0
  pRef <- STRef.new 0
  maskRef <- STRef.new initMask
  ST.for 0 n \i -> do
    isNested <- STRef.read nestedRef
    if isNested then pure unit
    else
      case unsafePartial (Array.unsafeIndex arr i) of
        node@(NodeDecl p _ imp _ _ _ _ rf _ _) -> do
          let
            needNorm = imp && hasFlag rf bitImportant
            pBit = webkitPropBit p
          if pBit /= 0 then do
            m0 <- STRef.read maskRef
            let mask1 = if (m0 .&. 1) == 0 then scanWebkitMask arr n 0 1 else m0
            if (mask1 .&. pBit) == 0 then do
              _ <- STRef.write (mask1 .|. pBit) maskRef
              _ <- STArray.push (mkPrefixedDecl node (webkitPropName pBit) needNorm) out
              _ <- STRef.modify (_ + 1) pRef
              _ <- STRef.modify (_ + 1) dRef
              if imp then do
                _ <- STRef.modify (_ + 1) iRef
                pure unit
              else pure unit
            else do
              _ <- STRef.write mask1 maskRef
              pure unit
          else pure unit
          if needNorm then do
            _ <- STArray.push (clearDeclImportant node) out
            pure unit
          else do
            _ <- STArray.push node out
            pure unit
          _ <- STRef.modify (_ + 1) dRef
          if imp then do
            _ <- STRef.modify (_ + 1) iRef
            pure unit
          else pure unit
        NodeComment _ _ _ _ _ _ _ -> do
          _ <- STRef.modify (_ + 1) cRef
          pure unit
        _ -> do
          _ <- STRef.write true nestedRef
          pure unit
  frozen <- STArray.unsafeFreeze out
  hasNested <- STRef.read nestedRef
  if hasNested then
    pure Nothing
  else do
    dAcc <- STRef.read dRef
    iAcc <- STRef.read iRef
    cAcc <- STRef.read cRef
    pAcc <- STRef.read pRef
    addRef dAcc cs.decls
    addRef iAcc cs.imp
    addRef cAcc cs.comments
    addRef pAcc cs.prefixed
    pure (Just frozen)

-- | Single self-recursive `do`-headed copy-on-write transform:
-- | - Pattern-matches ONLY the minimal fields needed for cleanliness checks (zero eager
-- |   clones of unchanged node string fields in purust!).
-- | - Clean leaf rules/at-rules are handled inline by `checkCleanLeafDecls`.
-- | - Dirty leaf rules (needing webkit prefixes / comment removal / important normalization)
-- |   use non-recursive stack-owned `transformDirtyLeaf` (zero Mutex locks in purust, zero
-- |   mutual recursion so gopurs preserves `Exec_`!).
transformArrCow :: forall r. BenchCounters r -> Array Node -> Int -> ST r (Maybe (Array Node))
transformArrCow cs arr initMask = do
  let n = Array.length arr
  out <- STArray.new
  dirtyRef <- STRef.new false
  rRef <- STRef.new 0
  aRef <- STRef.new 0
  dRef <- STRef.new 0
  iRef <- STRef.new 0
  cRef <- STRef.new 0
  pRef <- STRef.new 0
  maskRef <- STRef.new initMask
  ST.for 0 n \i ->
    case unsafePartial (Array.unsafeIndex arr i) of
      node@(NodeRule _ ns _ _ _ _ _ _ _ _ _) -> do
        _ <- STRef.modify (_ + 1) rRef
        let
          rn = Array.length ns
          leafRes = checkCleanLeafDecls ns rn 0 0 0
        if leafRes >= 0 then do
          _ <- STRef.modify (_ + rn) dRef
          if leafRes > 0 then do
            _ <- STRef.modify (_ + leafRes) iRef
            pure unit
          else pure unit
          isDirtyNow <- STRef.read dirtyRef
          if isDirtyNow then do
            _ <- STArray.push node out
            pure unit
          else pure unit
        else if leafRes == -1 then do
          mNs <- transformArrCow cs ns 0
          case mNs of
            Nothing -> do
              isDirtyNow <- STRef.read dirtyRef
              if isDirtyNow then do
                _ <- STArray.push node out
                pure unit
              else pure unit
            Just ns' -> do
              wasDirty <- STRef.read dirtyRef
              if not wasDirty then do
                _ <- STRef.write true dirtyRef
                ST.for 0 i \k -> do
                  _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
                  pure unit
              else pure unit
              _ <- STArray.push (withRuleNodes node ns') out
              pure unit
        else do
          let childMask = if leafRes <= -3 then (negate leafRes) - 3 else 0
          mLeaf <- transformDirtyLeaf cs ns rn childMask
          case mLeaf of
            Just ns' -> do
              wasDirty <- STRef.read dirtyRef
              if not wasDirty then do
                _ <- STRef.write true dirtyRef
                ST.for 0 i \k -> do
                  _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
                  pure unit
              else pure unit
              _ <- STArray.push (withRuleNodes node ns') out
              pure unit
            Nothing -> do
              mNs <- transformArrCow cs ns childMask
              case mNs of
                Nothing -> do
                  isDirtyNow <- STRef.read dirtyRef
                  if isDirtyNow then do
                    _ <- STArray.push node out
                    pure unit
                  else pure unit
                Just ns' -> do
                  wasDirty <- STRef.read dirtyRef
                  if not wasDirty then do
                    _ <- STRef.write true dirtyRef
                    ST.for 0 i \k -> do
                      _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
                      pure unit
                  else pure unit
                  _ <- STArray.push (withRuleNodes node ns') out
                  pure unit
      node@(NodeDecl p _ imp _ _ _ _ rf _ _) -> do
        let
          needNorm = imp && hasFlag rf bitImportant
          pBit = webkitPropBit p
        if needNorm then do
          wasDirty <- STRef.read dirtyRef
          if not wasDirty then do
            _ <- STRef.write true dirtyRef
            ST.for 0 i \k -> do
              _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
              pure unit
          else pure unit
        else pure unit
        if pBit /= 0 then do
          m0 <- STRef.read maskRef
          let mask1 = if (m0 .&. 1) == 0 then scanWebkitMask arr n 0 1 else m0
          if (mask1 .&. pBit) == 0 then do
            _ <- STRef.write (mask1 .|. pBit) maskRef
            wasDirty <- STRef.read dirtyRef
            if not wasDirty then do
              _ <- STRef.write true dirtyRef
              ST.for 0 i \k -> do
                _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
                pure unit
            else pure unit
            _ <- STArray.push (mkPrefixedDecl node (webkitPropName pBit) needNorm) out
            _ <- STRef.modify (_ + 1) pRef
            _ <- STRef.modify (_ + 1) dRef
            if imp then do
              _ <- STRef.modify (_ + 1) iRef
              pure unit
            else pure unit
          else do
            _ <- STRef.write mask1 maskRef
            pure unit
        else pure unit
        isDirtyNow <- STRef.read dirtyRef
        if isDirtyNow then do
          if needNorm then do
            _ <- STArray.push (clearDeclImportant node) out
            pure unit
          else do
            _ <- STArray.push node out
            pure unit
        else pure unit
        _ <- STRef.modify (_ + 1) dRef
        if imp then do
          _ <- STRef.modify (_ + 1) iRef
          pure unit
        else pure unit
      node@(NodeAtRule _ _ mNs _ _ _ _ _ _ _ _ _) -> do
        _ <- STRef.modify (_ + 1) aRef
        case mNs of
          Nothing -> do
            isDirtyNow <- STRef.read dirtyRef
            if isDirtyNow then do
              _ <- STArray.push node out
              pure unit
            else pure unit
          Just ns -> do
            let
              an = Array.length ns
              leafRes = checkCleanLeafDecls ns an 0 0 0
            if leafRes >= 0 then do
              _ <- STRef.modify (_ + an) dRef
              if leafRes > 0 then do
                _ <- STRef.modify (_ + leafRes) iRef
                pure unit
              else pure unit
              isDirtyNow <- STRef.read dirtyRef
              if isDirtyNow then do
                _ <- STArray.push node out
                pure unit
              else pure unit
            else if leafRes == -1 then do
              mNs' <- transformArrCow cs ns 0
              case mNs' of
                Nothing -> do
                  isDirtyNow <- STRef.read dirtyRef
                  if isDirtyNow then do
                    _ <- STArray.push node out
                    pure unit
                  else pure unit
                Just ns' -> do
                  wasDirty <- STRef.read dirtyRef
                  if not wasDirty then do
                    _ <- STRef.write true dirtyRef
                    ST.for 0 i \k -> do
                      _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
                      pure unit
                  else pure unit
                  _ <- STArray.push (withAtRuleNodes node ns') out
                  pure unit
            else do
              let childMask = if leafRes <= -3 then (negate leafRes) - 3 else 0
              mLeaf <- transformDirtyLeaf cs ns an childMask
              case mLeaf of
                Just ns' -> do
                  wasDirty <- STRef.read dirtyRef
                  if not wasDirty then do
                    _ <- STRef.write true dirtyRef
                    ST.for 0 i \k -> do
                      _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
                      pure unit
                  else pure unit
                  _ <- STArray.push (withAtRuleNodes node ns') out
                  pure unit
                Nothing -> do
                  mNs' <- transformArrCow cs ns childMask
                  case mNs' of
                    Nothing -> do
                      isDirtyNow <- STRef.read dirtyRef
                      if isDirtyNow then do
                        _ <- STArray.push node out
                        pure unit
                      else pure unit
                    Just ns' -> do
                      wasDirty <- STRef.read dirtyRef
                      if not wasDirty then do
                        _ <- STRef.write true dirtyRef
                        ST.for 0 i \k -> do
                          _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
                          pure unit
                      else pure unit
                      _ <- STArray.push (withAtRuleNodes node ns') out
                      pure unit
      NodeComment _ _ _ _ _ _ _ -> do
        wasDirty <- STRef.read dirtyRef
        if not wasDirty then do
          _ <- STRef.write true dirtyRef
          ST.for 0 i \k -> do
            _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
            pure unit
        else pure unit
        _ <- STRef.modify (_ + 1) cRef
        pure unit
  rAcc <- STRef.read rRef
  aAcc <- STRef.read aRef
  dAcc <- STRef.read dRef
  iAcc <- STRef.read iRef
  cAcc <- STRef.read cRef
  pAcc <- STRef.read pRef
  addRef rAcc cs.rules
  addRef aAcc cs.atRules
  addRef dAcc cs.decls
  addRef iAcc cs.imp
  addRef cAcc cs.comments
  addRef pAcc cs.prefixed
  frozen <- STArray.unsafeFreeze out
  isDirty <- STRef.read dirtyRef
  if isDirty then
    pure (Just frozen)
  else
    pure Nothing
