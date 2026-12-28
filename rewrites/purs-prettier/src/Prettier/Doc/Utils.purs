module Prettier.Doc.Utils
  ( propagateBreaks
  , willBreak
  , canBreak
  , removeLines
  , stripTrailingHardline
  , replaceEndOfLine
  ) where

import Prelude hiding (join)

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Data.String.Common as SC
import Data.String.Pattern (Pattern(..))
import Prettier.Doc.Builders (join)
import Prettier.Doc.Types (Doc(..), GroupId)

data WrapTag
  = WIndent
  | WDedent
  | WDedentToRoot
  | WMarkAsRoot
  | WAlignSpaces Int
  | WAlignString String
  | WLineSuffix
  | WIndentIfBreak GroupId Boolean
  | WLabel String

data PropFrame
  = PEnter Doc
  | PBuildConcat Int
  | PBuildFill Int
  | PBuildGroup (Maybe GroupId) Boolean
  | PBuildCondGroup (Maybe GroupId) Boolean Int
  | PBuildIfBreak (Maybe GroupId)
  | PBuildWrap WrapTag

data PropResult = PropResult Doc Boolean

applyWrap :: WrapTag -> Doc -> Doc
applyWrap tag inner = case tag of
  WIndent -> Indent inner
  WDedent -> Dedent inner
  WDedentToRoot -> DedentToRoot inner
  WMarkAsRoot -> MarkAsRoot inner
  WAlignSpaces n -> AlignSpaces n inner
  WAlignString s -> AlignString s inner
  WLineSuffix -> LineSuffix inner
  WIndentIfBreak gid neg -> IndentIfBreak gid neg inner
  WLabel lbl -> Label lbl inner

-- | Iterative bottom-up break propagation, matching Prettier's `propagateBreaks`.
-- |
-- | Uses explicit heap stacks in `ST` so arbitrarily deep doc trees never
-- | overflow the call stack on any target runtime (JS, Go, Rust, PHP, Python).
-- |
-- | Semantics matching Prettier 3.9.4:
-- |   - `BreakParent`, `Hardline`, and `LiteralLine` mark the nearest enclosing
-- |     non-conditional `Group` as `shouldBreak = true`.
-- |   - A breaking `Group` (explicit or propagated) propagates its break outward
-- |     to its enclosing non-conditional `Group`.
-- |   - A `ConditionalGroup` traverses all of its `states` (so inner groups get
-- |     break propagation), but child breaks do NOT set the `ConditionalGroup`'s
-- |     own `shouldBreak` flag. Only an explicit `shouldBreak = true` on the
-- |     `ConditionalGroup` propagates outward.
propagateBreaks :: Doc -> Doc
propagateBreaks rootDoc = ST.run do
  work <- STArray.new
  vals <- STArray.new
  void $ STArray.push (PEnter rootDoc) work
  ST.while
    ( do
        len <- STArray.length work
        pure (len > 0)
    )
    do
      mFrame <- STArray.pop work
      case mFrame of
        Nothing -> pure unit
        Just (PEnter doc) -> case doc of
          Empty -> void $ STArray.push (PropResult Empty false) vals
          Text _ -> void $ STArray.push (PropResult doc false) vals
          Line -> void $ STArray.push (PropResult Line false) vals
          Softline -> void $ STArray.push (PropResult Softline false) vals
          HardlineNoBreak -> void $ STArray.push (PropResult HardlineNoBreak false) vals
          LiteralLineNoBreak -> void $ STArray.push (PropResult LiteralLineNoBreak false) vals
          Trim -> void $ STArray.push (PropResult Trim false) vals
          LineSuffixBoundary -> void $ STArray.push (PropResult LineSuffixBoundary false) vals
          Hardline -> void $ STArray.push (PropResult Hardline true) vals
          LiteralLine -> void $ STArray.push (PropResult LiteralLine true) vals
          BreakParent -> void $ STArray.push (PropResult BreakParent true) vals
          Concat parts -> do
            let n = Array.length parts
            if n == 0 then
              void $ STArray.push (PropResult Empty false) vals
            else do
              void $ STArray.push (PBuildConcat n) work
              pushChildrenReverse parts work
          Fill parts -> do
            let n = Array.length parts
            if n == 0 then
              void $ STArray.push (PropResult (Fill []) false) vals
            else do
              void $ STArray.push (PBuildFill n) work
              pushChildrenReverse parts work
          Group gid sb body -> do
            void $ STArray.push (PBuildGroup gid sb) work
            void $ STArray.push (PEnter body) work
          ConditionalGroup gid sb states -> do
            let n = Array.length states
            if n == 0 then
              void $ STArray.push (PropResult (ConditionalGroup gid sb []) sb) vals
            else do
              void $ STArray.push (PBuildCondGroup gid sb n) work
              pushChildrenReverse states work
          IfBreak gid bDoc fDoc -> do
            void $ STArray.push (PBuildIfBreak gid) work
            void $ STArray.push (PEnter fDoc) work
            void $ STArray.push (PEnter bDoc) work
          Indent inner -> do
            void $ STArray.push (PBuildWrap WIndent) work
            void $ STArray.push (PEnter inner) work
          Dedent inner -> do
            void $ STArray.push (PBuildWrap WDedent) work
            void $ STArray.push (PEnter inner) work
          DedentToRoot inner -> do
            void $ STArray.push (PBuildWrap WDedentToRoot) work
            void $ STArray.push (PEnter inner) work
          MarkAsRoot inner -> do
            void $ STArray.push (PBuildWrap WMarkAsRoot) work
            void $ STArray.push (PEnter inner) work
          AlignSpaces n inner -> do
            void $ STArray.push (PBuildWrap (WAlignSpaces n)) work
            void $ STArray.push (PEnter inner) work
          AlignString s inner -> do
            void $ STArray.push (PBuildWrap (WAlignString s)) work
            void $ STArray.push (PEnter inner) work
          LineSuffix inner -> do
            void $ STArray.push (PBuildWrap WLineSuffix) work
            void $ STArray.push (PEnter inner) work
          IndentIfBreak gid neg inner -> do
            void $ STArray.push (PBuildWrap (WIndentIfBreak gid neg)) work
            void $ STArray.push (PEnter inner) work
          Label lbl inner -> do
            void $ STArray.push (PBuildWrap (WLabel lbl)) work
            void $ STArray.push (PEnter inner) work
        Just (PBuildWrap tag) -> do
          mRes <- STArray.pop vals
          case mRes of
            Just (PropResult inner b) ->
              void $ STArray.push (PropResult (applyWrap tag inner) b) vals
            Nothing -> pure unit
        Just (PBuildGroup gid origBreak) -> do
          mRes <- STArray.pop vals
          case mRes of
            Just (PropResult inner childBreaks) -> do
              let b = origBreak || childBreaks
              void $ STArray.push (PropResult (Group gid b inner) b) vals
            Nothing -> pure unit
        Just (PBuildIfBreak gid) -> do
          mFlat <- STArray.pop vals
          mBreak <- STArray.pop vals
          case mBreak, mFlat of
            Just (PropResult bDoc bBreaks), Just (PropResult fDoc fBreaks) ->
              void $ STArray.push (PropResult (IfBreak gid bDoc fDoc) (bBreaks || fBreaks)) vals
            _, _ -> pure unit
        Just (PBuildConcat n) -> do
          res <- popNResults n vals
          void $ STArray.push (PropResult (Concat res.docs) res.breaks) vals
        Just (PBuildFill n) -> do
          res <- popNResults n vals
          void $ STArray.push (PropResult (Fill res.docs) res.breaks) vals
        Just (PBuildCondGroup gid origBreak n) -> do
          res <- popNResults n vals
          -- ConditionalGroup does NOT absorb child breaks into its own shouldBreak flag.
          void $ STArray.push (PropResult (ConditionalGroup gid origBreak res.docs) origBreak) vals
  mFinal <- STArray.pop vals
  pure case mFinal of
    Just (PropResult d _) -> d
    Nothing -> rootDoc
  where
  pushChildrenReverse :: forall h. Array Doc -> STArray.STArray h PropFrame -> ST.ST h Unit
  pushChildrenReverse parts work = do
    let n = Array.length parts
    iRef <- STRef.new (n - 1)
    ST.while
      ( do
          i <- STRef.read iRef
          pure (i >= 0)
      )
      do
        i <- STRef.read iRef
        case Array.index parts i of
          Just child -> void $ STArray.push (PEnter child) work
          Nothing -> pure unit
        _ <- STRef.write (i - 1) iRef
        pure unit

  popNResults :: forall h. Int -> STArray.STArray h PropResult -> ST.ST h { docs :: Array Doc, breaks :: Boolean }
  popNResults n vals = do
    revDocs <- STArray.new
    anyBreakRef <- STRef.new false
    ST.for 0 n \_ -> do
      mItem <- STArray.pop vals
      case mItem of
        Just (PropResult d b) -> do
          void $ STArray.push d revDocs
          when b do
            _ <- STRef.write true anyBreakRef
            pure unit
        Nothing -> pure unit
    outDocs <- STArray.new
    len <- STArray.length revDocs
    iRef <- STRef.new (len - 1)
    ST.while
      ( do
          i <- STRef.read iRef
          pure (i >= 0)
      )
      do
        i <- STRef.read iRef
        mD <- STArray.peek i revDocs
        case mD of
          Just d -> void $ STArray.push d outDocs
          Nothing -> pure unit
        _ <- STRef.write (i - 1) iRef
        pure unit
    docs <- STArray.unsafeFreeze outDocs
    anyBreak <- STRef.read anyBreakRef
    pure { docs, breaks: anyBreak }

-- | Iterative check whether a doc will definitely break (matches Prettier's `willBreak`).
willBreak :: Doc -> Boolean
willBreak rootDoc = ST.run do
  stack <- STArray.new
  foundRef <- STRef.new false
  void $ STArray.push rootDoc stack
  ST.while
    ( do
        len <- STArray.length stack
        f <- STRef.read foundRef
        pure (not f && len > 0)
    )
    do
      mDoc <- STArray.pop stack
      case mDoc of
        Nothing -> pure unit
        Just doc -> case doc of
          Hardline -> do
            _ <- STRef.write true foundRef
            pure unit
          HardlineNoBreak -> do
            _ <- STRef.write true foundRef
            pure unit
          LiteralLine -> do
            _ <- STRef.write true foundRef
            pure unit
          LiteralLineNoBreak -> do
            _ <- STRef.write true foundRef
            pure unit
          BreakParent -> do
            _ <- STRef.write true foundRef
            pure unit
          Group _ true _ -> do
            _ <- STRef.write true foundRef
            pure unit
          ConditionalGroup _ true _ -> do
            _ <- STRef.write true foundRef
            pure unit
          Group _ false body -> void $ STArray.push body stack
          ConditionalGroup _ false states -> case Array.index states 0 of
            Just firstState -> void $ STArray.push firstState stack
            Nothing -> pure unit
          Concat parts -> pushArrayReverse parts stack
          Fill parts -> pushArrayReverse parts stack
          IfBreak _ bDoc fDoc -> do
            void $ STArray.push fDoc stack
            void $ STArray.push bDoc stack
          Indent inner -> void $ STArray.push inner stack
          Dedent inner -> void $ STArray.push inner stack
          DedentToRoot inner -> void $ STArray.push inner stack
          MarkAsRoot inner -> void $ STArray.push inner stack
          AlignSpaces _ inner -> void $ STArray.push inner stack
          AlignString _ inner -> void $ STArray.push inner stack
          LineSuffix inner -> void $ STArray.push inner stack
          IndentIfBreak _ _ inner -> void $ STArray.push inner stack
          Label _ inner -> void $ STArray.push inner stack
          Empty -> pure unit
          Text _ -> pure unit
          Line -> pure unit
          Softline -> pure unit
          Trim -> pure unit
          LineSuffixBoundary -> pure unit
  STRef.read foundRef

-- | Iterative check whether a doc contains any breakable line (matches Prettier's `canBreak`).
canBreak :: Doc -> Boolean
canBreak rootDoc = ST.run do
  stack <- STArray.new
  foundRef <- STRef.new false
  void $ STArray.push rootDoc stack
  ST.while
    ( do
        len <- STArray.length stack
        f <- STRef.read foundRef
        pure (not f && len > 0)
    )
    do
      mDoc <- STArray.pop stack
      case mDoc of
        Nothing -> pure unit
        Just doc -> case doc of
          Line -> do
            _ <- STRef.write true foundRef
            pure unit
          Softline -> do
            _ <- STRef.write true foundRef
            pure unit
          Hardline -> do
            _ <- STRef.write true foundRef
            pure unit
          HardlineNoBreak -> do
            _ <- STRef.write true foundRef
            pure unit
          LiteralLine -> do
            _ <- STRef.write true foundRef
            pure unit
          LiteralLineNoBreak -> do
            _ <- STRef.write true foundRef
            pure unit
          Group _ _ body -> void $ STArray.push body stack
          ConditionalGroup _ _ states -> case Array.index states 0 of
            Just firstState -> void $ STArray.push firstState stack
            Nothing -> pure unit
          Concat parts -> pushArrayReverse parts stack
          Fill parts -> pushArrayReverse parts stack
          IfBreak _ bDoc fDoc -> do
            void $ STArray.push fDoc stack
            void $ STArray.push bDoc stack
          Indent inner -> void $ STArray.push inner stack
          Dedent inner -> void $ STArray.push inner stack
          DedentToRoot inner -> void $ STArray.push inner stack
          MarkAsRoot inner -> void $ STArray.push inner stack
          AlignSpaces _ inner -> void $ STArray.push inner stack
          AlignString _ inner -> void $ STArray.push inner stack
          LineSuffix inner -> void $ STArray.push inner stack
          IndentIfBreak _ _ inner -> void $ STArray.push inner stack
          Label _ inner -> void $ STArray.push inner stack
          Empty -> pure unit
          Text _ -> pure unit
          BreakParent -> pure unit
          Trim -> pure unit
          LineSuffixBoundary -> pure unit
  STRef.read foundRef

pushArrayReverse :: forall h. Array Doc -> STArray.STArray h Doc -> ST.ST h Unit
pushArrayReverse parts stack = do
  let n = Array.length parts
  iRef <- STRef.new (n - 1)
  ST.while
    ( do
        i <- STRef.read iRef
        pure (i >= 0)
    )
    do
      i <- STRef.read iRef
      case Array.index parts i of
        Just d -> void $ STArray.push d stack
        Nothing -> pure unit
      _ <- STRef.write (i - 1) iRef
      pure unit

-- | Replace soft/normal lines with flat equivalents and `IfBreak` with `flatContents`.
removeLines :: Doc -> Doc
removeLines doc = case doc of
  Line -> Text " "
  Softline -> Empty
  IfBreak _ _ flatDoc -> removeLines flatDoc
  Concat parts -> Concat (map removeLines parts)
  Fill parts -> Fill (map removeLines parts)
  Group gid sb body -> Group gid sb (removeLines body)
  ConditionalGroup gid sb states -> ConditionalGroup gid sb (map removeLines states)
  Indent inner -> Indent (removeLines inner)
  Dedent inner -> Dedent (removeLines inner)
  DedentToRoot inner -> DedentToRoot (removeLines inner)
  MarkAsRoot inner -> MarkAsRoot (removeLines inner)
  AlignSpaces n inner -> AlignSpaces n (removeLines inner)
  AlignString s inner -> AlignString s (removeLines inner)
  LineSuffix inner -> LineSuffix (removeLines inner)
  IndentIfBreak gid neg inner -> IndentIfBreak gid neg (removeLines inner)
  Label lbl inner -> Label lbl (removeLines inner)
  _ -> doc

-- | Remove trailing `Hardline` / `LiteralLine` commands from a doc.
stripTrailingHardline :: Doc -> Doc
stripTrailingHardline doc = case doc of
  Hardline -> Empty
  LiteralLine -> Empty
  Concat parts ->
    let
      trimmed = stripParts parts
    in
      case Array.length trimmed of
        0 -> Empty
        1 -> case Array.index trimmed 0 of
          Just d -> d
          Nothing -> Empty
        _ -> Concat trimmed
  Fill parts -> Fill (stripParts parts)
  Group gid sb body -> Group gid sb (stripTrailingHardline body)
  Indent inner -> Indent (stripTrailingHardline inner)
  IndentIfBreak gid neg inner -> IndentIfBreak gid neg (stripTrailingHardline inner)
  LineSuffix inner -> LineSuffix (stripTrailingHardline inner)
  Label lbl inner -> Label lbl (stripTrailingHardline inner)
  IfBreak gid bDoc fDoc -> IfBreak gid (stripTrailingHardline bDoc) (stripTrailingHardline fDoc)
  _ -> doc
  where
  stripParts :: Array Doc -> Array Doc
  stripParts parts =
    let
      n = Array.length parts
    in
      if n == 0 then parts
      else case Array.index parts (n - 1) of
        Just Hardline -> stripParts (Array.slice 0 (n - 1) parts)
        Just LiteralLine -> stripParts (Array.slice 0 (n - 1) parts)
        Just BreakParent ->
          if n >= 2 then case Array.index parts (n - 2) of
            Just HardlineNoBreak -> stripParts (Array.slice 0 (n - 2) parts)
            Just LiteralLineNoBreak -> stripParts (Array.slice 0 (n - 2) parts)
            _ -> parts
          else parts
        Just lastDoc ->
          Array.snoc (Array.slice 0 (n - 1) parts) (stripTrailingHardline lastDoc)
        Nothing -> parts

-- | Replace embedded `"\n"` inside `Text` nodes with a replacement doc (typically `literalline`).
replaceEndOfLine :: Doc -> Doc -> Doc
replaceEndOfLine replacement doc = case doc of
  Text s ->
    let
      linesArr = SC.split (Pattern "\n") s
    in
      if Array.length linesArr <= 1 then doc
      else join replacement (map Text linesArr)
  Concat parts -> Concat (map (replaceEndOfLine replacement) parts)
  Fill parts -> Fill (map (replaceEndOfLine replacement) parts)
  Group gid sb body -> Group gid sb (replaceEndOfLine replacement body)
  ConditionalGroup gid sb states -> ConditionalGroup gid sb (map (replaceEndOfLine replacement) states)
  Indent inner -> Indent (replaceEndOfLine replacement inner)
  Dedent inner -> Dedent (replaceEndOfLine replacement inner)
  DedentToRoot inner -> DedentToRoot (replaceEndOfLine replacement inner)
  MarkAsRoot inner -> MarkAsRoot (replaceEndOfLine replacement inner)
  AlignSpaces n inner -> AlignSpaces n (replaceEndOfLine replacement inner)
  AlignString s inner -> AlignString s (replaceEndOfLine replacement inner)
  LineSuffix inner -> LineSuffix (replaceEndOfLine replacement inner)
  IndentIfBreak gid neg inner -> IndentIfBreak gid neg (replaceEndOfLine replacement inner)
  IfBreak gid bDoc fDoc -> IfBreak gid (replaceEndOfLine replacement bDoc) (replaceEndOfLine replacement fDoc)
  Label lbl inner -> Label lbl (replaceEndOfLine replacement inner)
  _ -> doc
