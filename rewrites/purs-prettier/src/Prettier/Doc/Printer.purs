module Prettier.Doc.Printer
  ( printDocToString
  , printDoc
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String.CodeUnits as CU
import Data.String.Common as SC
import Data.String.Pattern (Pattern(..), Replacement(..))
import Prettier.Doc.Types (Doc(..), EndOfLine(..), GroupId, PrintMode(..), PrintOptions, defaultOptions)
import Prettier.Doc.Utils (propagateBreaks)
import Prettier.Doc.Width (getStringWidth)

data IndentPart
  = IndentTab
  | IndentWidth Int
  | IndentStr String

newtype IndentState = IndentState
  { value :: String
  , length :: Int
  , queue :: Array IndentPart
  , root :: Maybe IndentState
  }

rootIndent :: IndentState
rootIndent = IndentState
  { value: ""
  , length: 0
  , queue: []
  , root: Nothing
  }

getRootIndent :: IndentState -> IndentState
getRootIndent (IndentState r) = fromMaybe rootIndent r.root

indentValue :: IndentState -> String
indentValue (IndentState r) = r.value

indentLength :: IndentState -> Int
indentLength (IndentState r) = r.length

repeatChar :: String -> Int -> String
repeatChar ch count
  | count <= 0 = ""
  | count == 1 = ch
  | count == 2 = ch <> ch
  | count == 4 = let p = ch <> ch in p <> p
  | otherwise = ST.run do
      arr <- STArray.new
      ST.for 0 count \_ -> void $ STArray.push ch arr
      frozen <- STArray.unsafeFreeze arr
      pure (SC.joinWith "" frozen)

generateIndent :: IndentState -> Maybe IndentPart -> PrintOptions -> IndentState
generateIndent (IndentState prev) mPart opts =
  let
    queue = case mPart of
      Nothing ->
        let n = Array.length prev.queue
        in if n == 0 then [] else Array.slice 0 (n - 1) prev.queue
      Just part -> Array.snoc prev.queue part
    built = buildIndentString queue opts
  in
    IndentState
      { value: built.value
      , length: built.length
      , queue
      , root: prev.root
      }

-- | Exact Prettier indent string computation (including `useTabs` tab-flushing semantics).
buildIndentString :: Array IndentPart -> PrintOptions -> { value :: String, length :: Int }
buildIndentString queue opts = ST.run do
  parts <- STArray.new
  lenRef <- STRef.new 0
  lastTabsRef <- STRef.new 0
  lastSpacesRef <- STRef.new 0
  let
    addTabs count = when (count > 0) do
      void $ STArray.push (repeatChar "\t" count) parts
      _ <- STRef.modify (_ + opts.tabWidth * count) lenRef
      pure unit
    addSpaces count = when (count > 0) do
      void $ STArray.push (repeatChar " " count) parts
      _ <- STRef.modify (_ + count) lenRef
      pure unit
    flushTabs = do
      lt <- STRef.read lastTabsRef
      addTabs lt
      _ <- STRef.write 0 lastTabsRef
      _ <- STRef.write 0 lastSpacesRef
      pure unit
    flushSpaces = do
      ls <- STRef.read lastSpacesRef
      addSpaces ls
      _ <- STRef.write 0 lastTabsRef
      _ <- STRef.write 0 lastSpacesRef
      pure unit
    flush =
      if opts.useTabs then flushTabs else flushSpaces
    n = Array.length queue
  ST.for 0 n \i -> do
    case Array.index queue i of
      Just IndentTab -> do
        flush
        if opts.useTabs then addTabs 1 else addSpaces opts.tabWidth
      Just (IndentStr s) -> do
        flush
        void $ STArray.push s parts
        _ <- STRef.modify (_ + CU.length s) lenRef
        pure unit
      Just (IndentWidth w) -> do
        _ <- STRef.modify (_ + 1) lastTabsRef
        _ <- STRef.modify (_ + w) lastSpacesRef
        pure unit
      Nothing -> pure unit
  flushSpaces
  frozen <- STArray.unsafeFreeze parts
  totalLen <- STRef.read lenRef
  pure { value: SC.joinWith "" frozen, length: totalLen }

makeIndent :: IndentState -> PrintOptions -> IndentState
makeIndent ind@(IndentState prev) opts =
  if endsWithIndentWidth prev.queue then
    generateIndent ind (Just IndentTab) opts
  else
    let
      stepStr = if opts.useTabs then "\t" else repeatChar " " opts.tabWidth
    in
      IndentState
        { value: prev.value <> stepStr
        , length: prev.length + opts.tabWidth
        , queue: Array.snoc prev.queue IndentTab
        , root: prev.root
        }

endsWithIndentWidth :: Array IndentPart -> Boolean
endsWithIndentWidth queue = case Array.last queue of
  Just (IndentWidth _) -> true
  _ -> false

makeDedent :: IndentState -> PrintOptions -> IndentState
makeDedent ind opts = generateIndent ind Nothing opts

makeAlignSpaces :: IndentState -> Int -> PrintOptions -> IndentState
makeAlignSpaces ind n opts
  | n == 0 = ind
  | n < 0 = makeDedent ind opts
  | otherwise = generateIndent ind (Just (IndentWidth n)) opts

makeAlignString :: IndentState -> String -> PrintOptions -> IndentState
makeAlignString ind s opts
  | s == "" = ind
  | otherwise = generateIndent ind (Just (IndentStr s)) opts

makeMarkAsRoot :: IndentState -> IndentState
makeMarkAsRoot ind@(IndentState r) = IndentState (r { root = Just ind })

-- | Worklist command for `printDocToString`:
-- | `Cmd indent mode doc fillOffset`
-- | `fillOffset` avoids slicing `Fill` arrays during incremental printing.
data Cmd = Cmd IndentState PrintMode Doc Int

-- | Lightweight worklist command for `fits` (omits `IndentState`).
data FitsCmd = FitsCmd PrintMode Doc Int

trailingIndentLen :: String -> Int -> Int
trailingIndentLen s slen = go (slen - 1) 0
  where
  go i acc
    | i < 0 = acc
    | otherwise = case CU.charAt i s of
        Just ch ->
          let c = toCharCode ch
          in if c == 0x20 || c == 0x09 then go (i - 1) (acc + 1) else acc
        Nothing -> acc

-- | Fast O(1)-fast-path trailing whitespace trim on rope chunk array.
trimRope :: forall h. STArray.STArray h String -> ST.ST h Int
trimRope chunks = do
  totalRef <- STRef.new 0
  doneRef <- STRef.new false
  ST.while
    ( do
        done <- STRef.read doneRef
        if done then pure false
        else do
          len <- STArray.length chunks
          pure (len > 0)
    )
    do
      mChunk <- STArray.pop chunks
      case mChunk of
        Nothing -> void $ STRef.write true doneRef
        Just s -> do
          let slen = CU.length s
          let trail = trailingIndentLen s slen
          if trail == 0 then do
            void $ STArray.push s chunks
            void $ STRef.write true doneRef
          else if trail == slen then
            void $ STRef.modify (_ + trail) totalRef
          else do
            void $ STRef.modify (_ + trail) totalRef
            void $ STArray.push (CU.take (slen - trail) s) chunks
            void $ STRef.write true doneRef
  STRef.read totalRef

-- | Iterative lookahead width measurement, matching Prettier's `fits`.
-- | Reads `restCommands` by index in O(1) without copying the main stack,
-- | and reuses caller-owned scratch `STArray`s to avoid per-Group allocations.
fits
  :: forall h
   . FitsCmd
  -> STArray.STArray h Cmd
  -> Int
  -> Int
  -> Boolean
  -> Map.Map GroupId PrintMode
  -> Boolean
  -> STArray.STArray h FitsCmd
  -> STArray.STArray h String
  -> ST.ST h Boolean
fits nextCmd restCommands restLen initRemaining initHasLineSuffix groupModeMap mustBeFlat cmds outChunks = do
  cLen0 <- STArray.length cmds
  when (cLen0 > 0) (void $ STArray.splice 0 cLen0 [] cmds)
  oLen0 <- STArray.length outChunks
  when (oLen0 > 0) (void $ STArray.splice 0 oLen0 [] outChunks)
  remRef <- STRef.new initRemaining
  restIdxRef <- STRef.new restLen
  hasPendingSpaceRef <- STRef.new false
  hasLineSuffixRef <- STRef.new initHasLineSuffix
  void $ STArray.push nextCmd cmds
  -- 0 = undecided, 1 = false, 2 = true
  resultRef <- STRef.new 0
  ST.while
    ( do
        res <- STRef.read resultRef
        if res /= 0 then pure false
        else do
          rem <- STRef.read remRef
          pure (rem >= 0)
    )
    do
      cLen <- STArray.length cmds
      if cLen == 0 then do
        rIdx <- STRef.read restIdxRef
        if rIdx <= 0 then
          void $ STRef.write 2 resultRef
        else do
          let nextIdx = rIdx - 1
          void $ STRef.write nextIdx restIdxRef
          mRest <- STArray.peek nextIdx restCommands
          case mRest of
            Just (Cmd _ rMode rDoc rOff) ->
              void $ STArray.push (FitsCmd rMode rDoc rOff) cmds
            Nothing ->
              void $ STRef.write 2 resultRef
      else do
        mTop <- STArray.pop cmds
        case mTop of
          Nothing -> pure unit
          Just (FitsCmd mode doc fillOff) -> case doc of
            Empty -> pure unit
            BreakParent -> pure unit
            Text s ->
              when (s /= "") do
                pending <- STRef.read hasPendingSpaceRef
                when pending do
                  void $ STArray.push " " outChunks
                  void $ STRef.modify (_ - 1) remRef
                  void $ STRef.write false hasPendingSpaceRef
                case CU.indexOf (Pattern "\n") s of
                  Just firstNl -> do
                    let headPart = CU.take firstNl s
                    when (headPart /= "") do
                      void $ STArray.push headPart outChunks
                      void $ STRef.modify (_ - getStringWidth headPart) remRef
                    remNow <- STRef.read remRef
                    void $ STRef.write (if remNow >= 0 then 2 else 1) resultRef
                  Nothing -> do
                    void $ STArray.push s outChunks
                    void $ STRef.modify (_ - getStringWidth s) remRef
            Concat parts ->
              pushFitsPartsReverse parts 0 mode cmds
            Fill parts ->
              pushFitsPartsReverse parts fillOff mode cmds
            Indent inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            Dedent inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            DedentToRoot inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            MarkAsRoot inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            AlignSpaces _ inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            AlignString _ inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            IndentIfBreak _ _ inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            Label _ inner ->
              void $ STArray.push (FitsCmd mode inner 0) cmds
            Trim -> do
              trimmed <- trimRope outChunks
              void $ STRef.modify (_ + trimmed) remRef
            Group _ shouldBreak contents ->
              if mustBeFlat && shouldBreak then
                void $ STRef.write 1 resultRef
              else do
                let groupMode = if shouldBreak then ModeBreak else mode
                void $ STArray.push (FitsCmd groupMode contents 0) cmds
            ConditionalGroup _ shouldBreak states ->
              if mustBeFlat && shouldBreak then
                void $ STRef.write 1 resultRef
              else do
                let groupMode = if shouldBreak then ModeBreak else mode
                let
                  chosen =
                    if groupMode == ModeBreak then
                      fromMaybe Empty (Array.last states)
                    else
                      fromMaybe Empty (Array.index states 0)
                void $ STArray.push (FitsCmd groupMode chosen 0) cmds
            IfBreak mGid breakContents flatContents -> do
              let
                groupMode = case mGid of
                  Just gid -> fromMaybe ModeFlat (Map.lookup gid groupModeMap)
                  Nothing -> mode
              let chosen = if groupMode == ModeBreak then breakContents else flatContents
              case chosen of
                Empty -> pure unit
                _ -> void $ STArray.push (FitsCmd mode chosen 0) cmds
            Line ->
              if mode == ModeBreak then
                void $ STRef.write 2 resultRef
              else
                void $ STRef.write true hasPendingSpaceRef
            Softline ->
              when (mode == ModeBreak) (void $ STRef.write 2 resultRef)
            Hardline ->
              void $ STRef.write 2 resultRef
            HardlineNoBreak ->
              void $ STRef.write 2 resultRef
            LiteralLine ->
              void $ STRef.write 2 resultRef
            LiteralLineNoBreak ->
              void $ STRef.write 2 resultRef
            LineSuffix _ ->
              void $ STRef.write true hasLineSuffixRef
            LineSuffixBoundary -> do
              hasSuf <- STRef.read hasLineSuffixRef
              when hasSuf (void $ STRef.write 1 resultRef)
  res <- STRef.read resultRef
  pure (res == 2)

pushFitsPartsReverse :: forall h. Array Doc -> Int -> PrintMode -> STArray.STArray h FitsCmd -> ST.ST h Unit
pushFitsPartsReverse parts startIdx mode cmds = do
  let n = Array.length parts
  iRef <- STRef.new (n - 1)
  ST.while
    ( do
        i <- STRef.read iRef
        pure (i >= startIdx)
    )
    do
      i <- STRef.read iRef
      case Array.index parts i of
        Just d -> void $ STArray.push (FitsCmd mode d 0) cmds
        Nothing -> pure unit
      _ <- STRef.write (i - 1) iRef
      pure unit

pushCmdPartsReverse :: forall h. Array Doc -> IndentState -> PrintMode -> STArray.STArray h Cmd -> ST.ST h Unit
pushCmdPartsReverse parts ind mode cmds = do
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
        Just d -> void $ STArray.push (Cmd ind mode d 0) cmds
        Nothing -> pure unit
      _ <- STRef.write (i - 1) iRef
      pure unit

flushLineSuffixes :: forall h. STArray.STArray h Cmd -> STArray.STArray h Cmd -> ST.ST h Unit
flushLineSuffixes lineSuffixes cmds = do
  ST.while
    ( do
        len <- STArray.length lineSuffixes
        pure (len > 0)
    )
    do
      mSuf <- STArray.pop lineSuffixes
      case mSuf of
        Just c -> void $ STArray.push c cmds
        Nothing -> pure unit

eolString :: EndOfLine -> String
eolString EolLF = "\n"
eolString EolCRLF = "\r\n"
eolString EolCR = "\r"

-- | Print a `Doc` using default options (`printWidth: 80, tabWidth: 2`).
printDoc :: Doc -> String
printDoc doc = printDocToString defaultOptions doc

-- | Iterative Prettier-faithful Doc IR printer (`printDocToString`).
-- |
-- | Uses an explicit `STArray` worklist stack and output string rope:
-- |   - O(1) amortized stack operations with zero host call-stack recursion.
-- |   - O(1) indexed lookahead from `fits` into the main command stack.
-- |   - Linear-time rope output finalized via a single `joinWith ""`.
printDocToString :: PrintOptions -> Doc -> String
printDocToString opts rawDoc =
  let
    doc0 = propagateBreaks rawDoc
    width = opts.printWidth
    newLine = eolString opts.endOfLine
    needsEolReplace = opts.endOfLine /= EolLF
  in
    ST.run do
      groupModeRef <- STRef.new (Map.empty :: Map.Map GroupId PrintMode)
      posRef <- STRef.new 0
      shouldRemeasureRef <- STRef.new false
      cmds <- STArray.new
      lineSuffixes <- STArray.new
      out <- STArray.new
      fitsCmds <- STArray.new
      fitsOutChunks <- STArray.new
      void $ STArray.push (Cmd rootIndent ModeBreak doc0 0) cmds
      ST.while
        ( do
            len <- STArray.length cmds
            pure (len > 0)
        )
        do
          mTop <- STArray.pop cmds
          case mTop of
            Nothing -> pure unit
            Just (Cmd ind mode doc fillOff) -> case doc of
              Empty -> pure unit
              BreakParent -> pure unit
              Text s -> do
                let formatted = if needsEolReplace then SC.replaceAll (Pattern "\n") (Replacement newLine) s else s
                when (formatted /= "") do
                  void $ STArray.push formatted out
                  remLen <- STArray.length cmds
                  when (remLen > 0) do
                    case CU.lastIndexOf (Pattern "\n") s of
                      Just lastNl -> do
                        let tailPart = CU.drop (lastNl + 1) s
                        void $ STRef.write (getStringWidth tailPart) posRef
                      Nothing ->
                        void $ STRef.modify (_ + getStringWidth s) posRef
              Concat parts ->
                pushCmdPartsReverse parts ind mode cmds
              Indent inner ->
                void $ STArray.push (Cmd (makeIndent ind opts) mode inner 0) cmds
              Dedent inner ->
                void $ STArray.push (Cmd (makeDedent ind opts) mode inner 0) cmds
              DedentToRoot inner ->
                void $ STArray.push (Cmd (getRootIndent ind) mode inner 0) cmds
              MarkAsRoot inner ->
                void $ STArray.push (Cmd (makeMarkAsRoot ind) mode inner 0) cmds
              AlignSpaces n inner ->
                void $ STArray.push (Cmd (makeAlignSpaces ind n opts) mode inner 0) cmds
              AlignString s inner ->
                void $ STArray.push (Cmd (makeAlignString ind s opts) mode inner 0) cmds
              Trim -> do
                trimmed <- trimRope out
                _ <- STRef.modify (_ - trimmed) posRef
                pure unit
              Label _ inner ->
                void $ STArray.push (Cmd ind mode inner 0) cmds
              Group mGid shouldBreak contents -> do
                remeasure <- STRef.read shouldRemeasureRef
                chosenMode <-
                  if mode == ModeFlat && not remeasure then
                    pure (if shouldBreak then ModeBreak else ModeFlat)
                  else do
                    _ <- STRef.write false shouldRemeasureRef
                    if shouldBreak then pure ModeBreak
                    else do
                      pos <- STRef.read posRef
                      let remainingWidth = width - pos
                      sufLen <- STArray.length lineSuffixes
                      cmdLen <- STArray.length cmds
                      gMap <- STRef.read groupModeRef
                      ok <- fits (FitsCmd ModeFlat contents 0) cmds cmdLen remainingWidth (sufLen > 0) gMap false fitsCmds fitsOutChunks
                      pure (if ok then ModeFlat else ModeBreak)
                void $ STArray.push (Cmd ind chosenMode contents 0) cmds
                case mGid of
                  Just gid -> do
                    _ <- STRef.modify (Map.insert gid chosenMode) groupModeRef
                    pure unit
                  Nothing -> pure unit
              ConditionalGroup mGid shouldBreak states -> do
                remeasure <- STRef.read shouldRemeasureRef
                let firstState = fromMaybe Empty (Array.index states 0)
                let lastState = fromMaybe Empty (Array.last states)
                chosenCmd <-
                  if mode == ModeFlat && not remeasure then
                    pure (Cmd ind (if shouldBreak then ModeBreak else ModeFlat) firstState 0)
                  else do
                    _ <- STRef.write false shouldRemeasureRef
                    if shouldBreak then
                      pure (Cmd ind ModeBreak lastState 0)
                    else do
                      pos <- STRef.read posRef
                      let remainingWidth = width - pos
                      sufLen <- STArray.length lineSuffixes
                      cmdLen <- STArray.length cmds
                      gMap <- STRef.read groupModeRef
                      let numStates = Array.length states
                      if numStates == 0 then
                        pure (Cmd ind ModeBreak Empty 0)
                      else do
                        foundRef <- STRef.new (Nothing :: Maybe Cmd)
                        idxRef <- STRef.new 0
                        let lastTry = if numStates <= 1 then 0 else numStates - 2
                        ST.while
                          ( do
                              f <- STRef.read foundRef
                              i <- STRef.read idxRef
                              pure (isNothing f && i <= lastTry)
                          )
                          do
                            i <- STRef.read idxRef
                            let stDoc = fromMaybe Empty (Array.index states i)
                            ok <- fits (FitsCmd ModeFlat stDoc 0) cmds cmdLen remainingWidth (sufLen > 0) gMap false fitsCmds fitsOutChunks
                            when ok do
                              _ <- STRef.write (Just (Cmd ind ModeFlat stDoc 0)) foundRef
                              pure unit
                            _ <- STRef.write (i + 1) idxRef
                            pure unit
                        mFound <- STRef.read foundRef
                        pure (fromMaybe (Cmd ind ModeBreak lastState 0) mFound)
                void $ STArray.push chosenCmd cmds
                case mGid of
                  Just gid -> do
                    let Cmd _ chosenMode _ _ = chosenCmd
                    _ <- STRef.modify (Map.insert gid chosenMode) groupModeRef
                    pure unit
                  Nothing -> pure unit
              Fill parts -> do
                let totalLen = Array.length parts
                let remParts = totalLen - fillOff
                when (remParts > 0) do
                  pos <- STRef.read posRef
                  let remainingWidth = width - pos
                  sufLen <- STArray.length lineSuffixes
                  let hasSuf = sufLen > 0
                  gMap <- STRef.read groupModeRef
                  let content = fromMaybe Empty (Array.index parts fillOff)
                  contentFits <- fits (FitsCmd ModeFlat content 0) cmds 0 remainingWidth hasSuf gMap true fitsCmds fitsOutChunks
                  if remParts == 1 then do
                    let cMode = if contentFits then ModeFlat else ModeBreak
                    void $ STArray.push (Cmd ind cMode content 0) cmds
                  else do
                    let whitespace = fromMaybe Empty (Array.index parts (fillOff + 1))
                    if remParts == 2 then do
                      let cMode = if contentFits then ModeFlat else ModeBreak
                      void $ STArray.push (Cmd ind cMode whitespace 0) cmds
                      void $ STArray.push (Cmd ind cMode content 0) cmds
                    else do
                      let secondContent = fromMaybe Empty (Array.index parts (fillOff + 2))
                      let pairDoc = Concat [ content, whitespace, secondContent ]
                      pairFits <- fits (FitsCmd ModeFlat pairDoc 0) cmds 0 remainingWidth hasSuf gMap true fitsCmds fitsOutChunks
                      void $ STArray.push (Cmd ind mode doc (fillOff + 2)) cmds
                      if pairFits then do
                        void $ STArray.push (Cmd ind ModeFlat whitespace 0) cmds
                        void $ STArray.push (Cmd ind ModeFlat content 0) cmds
                      else if contentFits then do
                        void $ STArray.push (Cmd ind ModeBreak whitespace 0) cmds
                        void $ STArray.push (Cmd ind ModeFlat content 0) cmds
                      else do
                        void $ STArray.push (Cmd ind ModeBreak whitespace 0) cmds
                        void $ STArray.push (Cmd ind ModeBreak content 0) cmds
              IfBreak mGid breakContents flatContents -> do
                gMap <- STRef.read groupModeRef
                let
                  mGroupMode = case mGid of
                    Just gid -> Map.lookup gid gMap
                    Nothing -> Just mode
                case mGroupMode of
                  Just ModeBreak -> case breakContents of
                    Empty -> pure unit
                    _ -> void $ STArray.push (Cmd ind mode breakContents 0) cmds
                  Just ModeFlat -> case flatContents of
                    Empty -> pure unit
                    _ -> void $ STArray.push (Cmd ind mode flatContents 0) cmds
                  Nothing -> pure unit
              IndentIfBreak gid negateFlag inner -> do
                gMap <- STRef.read groupModeRef
                case Map.lookup gid gMap of
                  Just ModeBreak ->
                    let nextDoc = if negateFlag then inner else Indent inner
                    in void $ STArray.push (Cmd ind mode nextDoc 0) cmds
                  Just ModeFlat ->
                    let nextDoc = if negateFlag then Indent inner else inner
                    in void $ STArray.push (Cmd ind mode nextDoc 0) cmds
                  Nothing -> pure unit
              LineSuffix inner ->
                void $ STArray.push (Cmd ind mode inner 0) lineSuffixes
              LineSuffixBoundary -> do
                sufLen <- STArray.length lineSuffixes
                when (sufLen > 0) do
                  void $ STArray.push (Cmd ind mode HardlineNoBreak 0) cmds
              Line ->
                if mode == ModeFlat then do
                  void $ STArray.push " " out
                  _ <- STRef.modify (_ + 1) posRef
                  pure unit
                else
                  emitLineBreak false ind mode doc lineSuffixes cmds out posRef newLine
              Softline ->
                if mode == ModeFlat then
                  pure unit
                else
                  emitLineBreak false ind mode doc lineSuffixes cmds out posRef newLine
              Hardline -> do
                when (mode == ModeFlat) do
                  _ <- STRef.write true shouldRemeasureRef
                  pure unit
                emitLineBreak false ind mode doc lineSuffixes cmds out posRef newLine
              HardlineNoBreak -> do
                when (mode == ModeFlat) do
                  _ <- STRef.write true shouldRemeasureRef
                  pure unit
                emitLineBreak false ind mode doc lineSuffixes cmds out posRef newLine
              LiteralLine -> do
                when (mode == ModeFlat) do
                  _ <- STRef.write true shouldRemeasureRef
                  pure unit
                emitLineBreak true ind mode doc lineSuffixes cmds out posRef newLine
              LiteralLineNoBreak -> do
                when (mode == ModeFlat) do
                  _ <- STRef.write true shouldRemeasureRef
                  pure unit
                emitLineBreak true ind mode doc lineSuffixes cmds out posRef newLine
          cmdLenNow <- STArray.length cmds
          when (cmdLenNow == 0) do
            sufLenNow <- STArray.length lineSuffixes
            when (sufLenNow > 0) do
              flushLineSuffixes lineSuffixes cmds
      frozen <- STArray.unsafeFreeze out
      pure (SC.joinWith "" frozen)

emitLineBreak
  :: forall h
   . Boolean
  -> IndentState
  -> PrintMode
  -> Doc
  -> STArray.STArray h Cmd
  -> STArray.STArray h Cmd
  -> STArray.STArray h String
  -> STRef.STRef h Int
  -> String
  -> ST.ST h Unit
emitLineBreak isLiteral ind mode doc lineSuffixes cmds out posRef newLine = do
  sufLen <- STArray.length lineSuffixes
  if sufLen > 0 then do
    void $ STArray.push (Cmd ind mode doc 0) cmds
    flushLineSuffixes lineSuffixes cmds
  else if isLiteral then do
    void $ STArray.push newLine out
    let rInd = getRootIndent ind
    let rVal = indentValue rInd
    when (rVal /= "") do
      void $ STArray.push rVal out
    _ <- STRef.write (indentLength rInd) posRef
    pure unit
  else do
    void $ trimRope out
    void $ STArray.push newLine out
    let iv = indentValue ind
    when (iv /= "") do
      void $ STArray.push iv out
    _ <- STRef.write (indentLength ind) posRef
    pure unit
