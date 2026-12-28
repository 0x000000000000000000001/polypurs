module Data.Yaml.Parser
  ( parse
  , parseWith
  , parseDocuments
  , parseDocumentsWith
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String as String
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Data.Yaml.Escape (foldMultilineSegments, parseDoubleQuoted, parseSingleQuoted)
import Data.Yaml.Scalar (applyTag, resolvePlainScalar)
import Data.Yaml.Types (ParseOptions, SourcePos, YamlError(..), YamlValue(..), deepEq, defaultParseOptions)
import Partial.Unsafe (unsafePartial)

-- | Parse a single YAML 1.2 document using default options.
-- | Empty or comment-only inputs parse as YNull.
parse :: String -> Either YamlError YamlValue
parse = parseWith defaultParseOptions

-- | Parse a single YAML 1.2 document with custom options.
parseWith :: ParseOptions -> String -> Either YamlError YamlValue
parseWith opts input = do
  docs <- parseDocumentsWith opts input
  case Array.index docs 0 of
    Nothing -> Right YNull
    Just d -> Right d

-- | Parse all YAML documents in a multi-document stream using default options.
parseDocuments :: String -> Either YamlError (Array YamlValue)
parseDocuments = parseDocumentsWith defaultParseOptions

-- | Parse all YAML documents in a multi-document stream with custom options.
parseDocumentsWith :: ParseOptions -> String -> Either YamlError (Array YamlValue)
parseDocumentsWith opts input = do
  cps <- normalizeInput input
  let
    initSt =
      { cps
      , len: Array.length cps
      , pos: 0
      , line: 1
      , col: 1
      , anchors: []
      , tagHandles: defaultTagHandles
      , opts
      , depth: 0
      }
  parseStream initSt Nil

type ParserState =
  { cps :: Array CP.CodePoint
  , len :: Int
  , pos :: Int
  , line :: Int
  , col :: Int
  , anchors :: Array (Tuple String YamlValue)
  , tagHandles :: Array (Tuple String String)
  , opts :: ParseOptions
  , depth :: Int
  }

type PResult a = Either YamlError { value :: a, state :: ParserState }

type NodeProps =
  { anchor :: Maybe String
  , tag :: Maybe String
  , tagPos :: SourcePos
  }

data Chomping
  = Clip
  | Strip
  | Keep

data BlockLine
  = BEmpty
  | BNormal String
  | BMoreIndented String

data RawMapEntry
  = MergeEntry SourcePos YamlValue
  | KeyValEntry SourcePos YamlValue YamlValue

defaultTagHandles :: Array (Tuple String String)
defaultTagHandles =
  [ Tuple "!!" "tag:yaml.org,2002:" ]

-- | YAML 1.2 section 5.1 [1] c-printable character set.
isPrintableYaml :: Int -> Boolean
isPrintableYaml c =
  c == 0x09
    || c == 0x0A
    || c == 0x0D
    || (c >= 0x20 && c <= 0x7E)
    || c == 0x85
    || (c >= 0xA0 && c <= 0xD7FF)
    || (c >= 0xE000 && c <= 0xFFFD)
    || (c >= 0x10000 && c <= 0x10FFFF)

-- | Strip optional leading UTF-8 BOM, validate YAML 1.2 printable characters,
-- | and normalize CRLF / CR line endings to LF.
-- | Fast-paths clean LF-only inputs without copying the codepoint array.
normalizeInput :: String -> Either YamlError (Array CP.CodePoint)
normalizeInput input =
  let
    raw = CP.toCodePointArray input
    rawLen = Array.length raw
    hasBom = rawLen > 0 && fromEnum (unsafePartial (Array.unsafeIndex raw 0)) == 0xFEFF
  in
    if not hasBom then
      case scanCleanInput raw rawLen of
        Left err -> Left err
        Right true -> Right raw
        Right false -> normalizeSlow raw rawLen 0
    else
      normalizeSlow raw rawLen 1

scanCleanInput :: Array CP.CodePoint -> Int -> Either YamlError Boolean
scanCleanInput raw rawLen = tailRec go { i: 0, ln: 1, cl: 1 }
  where
  go { i, ln, cl }
    | i >= rawLen = Done (Right true)
    | otherwise =
        let c = fromEnum (unsafePartial (Array.unsafeIndex raw i))
        in
          if c == 0x0A then
            Loop { i: i + 1, ln: ln + 1, cl: 1 }
          else if c == 0x0D then
            Done (Right false)
          else if c >= 0x20 && c <= 0x7E then
            Loop { i: i + 1, ln, cl: cl + 1 }
          else if isPrintableYaml c then
            Loop { i: i + 1, ln, cl: cl + 1 }
          else
            Done (Left (YamlError { pos: { line: ln, column: cl }, message: "Disallowed control character in YAML input" }))

normalizeSlow :: Array CP.CodePoint -> Int -> Int -> Either YamlError (Array CP.CodePoint)
normalizeSlow raw rawLen startIdx =
  let
    lf = fromMaybe (CP.codePointFromChar '\n') (toEnum 0x0A)
  in
    ST.run do
      out <- STArray.new
      idxRef <- STRef.new startIdx
      lineRef <- STRef.new 1
      colRef <- STRef.new 1
      errRef <- STRef.new (Nothing :: Maybe YamlError)
      ST.while
        ( do
            i <- STRef.read idxRef
            e <- STRef.read errRef
            pure (i < rawLen && not (isJust e))
        )
        do
          i <- STRef.read idxRef
          let cp = unsafePartial (Array.unsafeIndex raw i)
          let c = fromEnum cp
          if not (isPrintableYaml c) then do
            ln <- STRef.read lineRef
            cl <- STRef.read colRef
            void (STRef.write (Just (YamlError { pos: { line: ln, column: cl }, message: "Disallowed control character in YAML input" })) errRef)
          else if c == 0x0D then do
            _ <- STArray.push lf out
            _ <- STRef.modify (_ + 1) lineRef
            _ <- STRef.write 1 colRef
            if i + 1 < rawLen && fromEnum (unsafePartial (Array.unsafeIndex raw (i + 1))) == 0x0A then
              void (STRef.write (i + 2) idxRef)
            else
              void (STRef.write (i + 1) idxRef)
          else if c == 0x0A then do
            _ <- STArray.push lf out
            _ <- STRef.modify (_ + 1) lineRef
            _ <- STRef.write 1 colRef
            void (STRef.write (i + 1) idxRef)
          else do
            _ <- STArray.push cp out
            _ <- STRef.modify (_ + 1) colRef
            void (STRef.write (i + 1) idxRef)
      maybeErr <- STRef.read errRef
      case maybeErr of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

-- ---------------------------------------------------------------------------
-- Stream & Directives
-- ---------------------------------------------------------------------------

-- | Parse a multi-document stream using tailRec for O(1) stack space on streams
-- | with thousands of documents.
parseStream :: ParserState -> List YamlValue -> Either YamlError (Array YamlValue)
parseStream initSt initDocs = tailRec go { st: initSt, docs: initDocs }
  where
  go { st: st0, docs } =
    let
      st1 = skipBlankAndCommentLines st0
    in
      if isEof st1 then
        Done (Right (Array.fromFoldable (List.reverse docs)))
      else if isDocEndMarker st1 then
        case consumeDocEndMarker st1 of
          Left err -> Done (Left err)
          Right stAfterEnd ->
            let resetSt = stAfterEnd { anchors = [], tagHandles = defaultTagHandles }
            in Loop { st: resetSt, docs }
      else
        case parseDirectives (st1 { anchors = [], tagHandles = defaultTagHandles }) of
          Left err -> Done (Left err)
          Right dirRes ->
            let
              st2 = skipBlankAndCommentLines dirRes.state
            in
              if dirRes.sawDirective then
                if not (isDocStartMarker st2) then
                  Done (Left (errAt st2 "Directives must be followed by document start marker '---'"))
                else
                  stepExplicitDoc st2 docs
              else if isDocStartMarker st2 then
                stepExplicitDoc st2 docs
              else
                stepDocBody st2 docs

  stepExplicitDoc st0 docs =
    let
      st1 = advanceBy 3 st0 -- consume '---'
      st2 = skipInlineSpaces st1
      c = peek st2
    in
      if c == -1 then
        Done (Right (Array.fromFoldable (List.reverse (Cons YNull docs))))
      else if c == 0x0A || c == 0x23 then
        let
          st3 = skipToAfterNewline st2
          st4 = skipBlankAndCommentLines st3
        in
          if isEof st4 || isDocStartMarker st4 || isDocEndMarker st4 then
            Loop { st: st4, docs: Cons YNull docs }
          else
            stepDocBody st4 docs
      else
        case parseRootInlineNode st2 of
          Left err -> Done (Left err)
          Right r -> stepAfterDoc r.state (Cons r.value docs)

  stepDocBody st0 docs =
    if peek st0 == 0x09 then
      Done (Left (errAt st0 "Tab character cannot be used for indentation"))
    else
      case parseBlockNode (-1) false st0 of
        Left err -> Done (Left err)
        Right r -> stepAfterDoc r.state (Cons r.value docs)

  stepAfterDoc st0 docs =
    let
      st3 = skipBlankAndCommentLines st0
    in
      if isEof st3 then
        Done (Right (Array.fromFoldable (List.reverse docs)))
      else if isDocEndMarker st3 then
        case consumeDocEndMarker st3 of
          Left err -> Done (Left err)
          Right stAfterEnd ->
            Loop { st: stAfterEnd { anchors = [], tagHandles = defaultTagHandles }, docs }
      else if isDocStartMarker st3 then
        Loop { st: st3 { anchors = [], tagHandles = defaultTagHandles }, docs }
      else if st3.col == 1 && peek st3 == 0x25 then
        Done (Left (errAt st3 "Directives require a preceding '...' document end marker"))
      else
        Done (Left (errAt st3 "Unexpected content at document root"))

consumeDocEndMarker :: ParserState -> Either YamlError ParserState
consumeDocEndMarker st0 =
  let
    st1 = skipInlineSpaces (advanceBy 3 st0)
    c = peek st1
  in
    if c == -1 then Right st1
    else if c == 0x0A then Right (advance st1)
    else if c == 0x23 then Right (skipToAfterNewline st1)
    else Left (errAt st1 "Unexpected trailing content after '...' document end marker")

parseDirectives :: ParserState -> Either YamlError { state :: ParserState, sawDirective :: Boolean }
parseDirectives initSt =
  tailRec go { st: initSt, sawAny: false, sawYaml: false, declaredHandles: [] }
  where
  go { st: st0, sawAny, sawYaml, declaredHandles } =
    let
      st = skipBlankAndCommentLines st0
    in
      if st.col == 1 && peek st == 0x25 then
        let
          st1 = advance st
          nameEnd = scanNonSpace st1
          name = sliceCps st1.cps st1.pos nameEnd
          st2 = skipInlineSpaces (advanceBy (nameEnd - st1.pos) st1)
        in
          case name of
            "YAML" ->
              if sawYaml then
                Done (Left (errAt st "Duplicate %YAML directive in same document"))
              else
                let
                  verEnd = scanNonSpace st2
                  ver = sliceCps st2.cps st2.pos verEnd
                  st3 = skipToEndOfLine (advanceBy (verEnd - st2.pos) st2)
                in
                  if not (isValidYamlVersion ver) then
                    Done (Left (errAt st2 ("Invalid or unsupported %YAML version: '" <> ver <> "'")))
                  else if not (isEof st3) && peek st3 /= 0x0A then
                    Done (Left (errAt st3 "Unexpected trailing content in %YAML directive"))
                  else
                    Loop { st: consumeOptNewline st3, sawAny: true, sawYaml: true, declaredHandles }
            "TAG" ->
              let
                handleEnd = scanNonSpace st2
                handle = sliceCps st2.cps st2.pos handleEnd
                st3 = skipInlineSpaces (advanceBy (handleEnd - st2.pos) st2)
                prefixEnd = scanNonSpace st3
                prefix = sliceCps st3.cps st3.pos prefixEnd
                st4 = skipToEndOfLine (advanceBy (prefixEnd - st3.pos) st3)
              in
                if handle == "" || prefix == "" || not (isValidTagHandle handle) then
                  Done (Left (errAt st2 "Invalid %TAG directive syntax"))
                else if Array.elem handle declaredHandles then
                  Done (Left (errAt st ("Duplicate %TAG directive for handle '" <> handle <> "'")))
                else if not (isEof st4) && peek st4 /= 0x0A then
                  Done (Left (errAt st4 "Unexpected trailing content in %TAG directive"))
                else
                  let
                    updated = Array.cons (Tuple handle prefix) st4.tagHandles
                  in
                    Loop
                      { st: consumeOptNewline (st4 { tagHandles = updated })
                      , sawAny: true
                      , sawYaml
                      , declaredHandles: Array.snoc declaredHandles handle
                      }
            "" ->
              Done (Left (errAt st "Empty directive name after '%'"))
            _ ->
              -- YAML 1.2 section 6.8: unknown directives are ignored
              Loop { st: skipToAfterNewline st2, sawAny: true, sawYaml, declaredHandles }
      else
        Done (Right { state: st, sawDirective: sawAny })

isValidYamlVersion :: String -> Boolean
isValidYamlVersion ver =
  let
    cps = CP.toCodePointArray ver
    len = Array.length cps
  in
    -- Require major version 1 and numeric minor version (e.g. "1.2", "1.1", "1.3")
    len >= 3
      && cpCodeAt cps 0 == 0x31
      && cpCodeAt cps 1 == 0x2E
      && allDigits cps 2 len

allDigits :: Array CP.CodePoint -> Int -> Int -> Boolean
allDigits cps start len = tailRec go start
  where
  go i
    | i >= len = Done (i > start)
    | otherwise =
        let c = cpCodeAt cps i
        in if c >= 0x30 && c <= 0x39 then Loop (i + 1) else Done false

isValidTagHandle :: String -> Boolean
isValidTagHandle h =
  let
    cps = CP.toCodePointArray h
    len = Array.length cps
  in
    if len == 1 then cpCodeAt cps 0 == 0x21 -- "!"
    else if len == 2 then cpCodeAt cps 0 == 0x21 && cpCodeAt cps 1 == 0x21 -- "!!"
    else cpCodeAt cps 0 == 0x21 && cpCodeAt cps (len - 1) == 0x21

-- | Parse a node appearing on the same line after '--- '.
parseRootInlineNode :: ParserState -> PResult YamlValue
parseRootInlineNode st0 =
  -- Inline after '---', parentIndent is -1 so block scalars / nested blocks can indent >= 1
  parseBlockNode (-1) false st0

-- ---------------------------------------------------------------------------
-- Node Properties (&anchor and !tag)
-- ---------------------------------------------------------------------------

emptyProps :: SourcePos -> NodeProps
emptyProps pos = { anchor: Nothing, tag: Nothing, tagPos: pos }

parseNodeProps :: ParserState -> PResult NodeProps
parseNodeProps st0 = parseNodePropsOnto (emptyProps (currentPos st0)) st0

parseNodePropsOnto :: NodeProps -> ParserState -> PResult NodeProps
parseNodePropsOnto initProps st0 = tailRec go { props: initProps, st: st0 }
  where
  go { props, st } =
    let c = peek st
    in
      if c == 0x26 then -- '&' anchor
        if isJust props.anchor then
          Done (Left (errAt st "Duplicate anchor on the same node"))
        else
          let
            st1 = advance st
            endPos = scanAnchorName st1
            name = sliceCps st1.cps st1.pos endPos
          in
            if name == "" then
              Done (Left (errAt st "Empty anchor name after '&'"))
            else
              let st2 = skipInlineSpaces (advanceBy (endPos - st1.pos) st1)
              in Loop { props: props { anchor = Just name }, st: st2 }
      else if c == 0x21 then -- '!' tag
        if isJust props.tag then
          Done (Left (errAt st "Duplicate tag on the same node"))
        else
          case parseTagToken st of
            Left err -> Done (Left err)
            Right tr ->
              let st2 = skipInlineSpaces tr.state
              in Loop { props: props { tag = Just tr.value, tagPos = currentPos st }, st: st2 }
      else
        Done (Right { value: props, state: st })

parseTagToken :: ParserState -> PResult String
parseTagToken st0 =
  let
    st1 = advance st0 -- skip '!'
    c = peek st1
  in
    if c == 0x3C then -- '!<verbatim>'
      let
        st2 = advance st1
        endIdx = scanUntilChar st2 0x3E
      in
        if endIdx >= st2.len || cpCodeAt st2.cps endIdx /= 0x3E then
          Left (errAt st0 "Unterminated verbatim tag '!<...>'")
        else
          let uri = sliceCps st2.cps st2.pos endIdx
          in
            if uri == "" then
              Left (errAt st0 "Empty verbatim tag '!<>'")
            else
              Right { value: uri, state: advanceBy (endIdx - st2.pos + 1) st2 }
    else
      let
        endIdx = scanTagChars st1
        rawSuffix = sliceCps st1.cps st1.pos endIdx
        stAfter = advanceBy (endIdx - st1.pos) st1
      in
        if rawSuffix == "" then
          -- Non-specific tag '!'
          Right { value: "!", state: stAfter }
        else if cpCodeAt st1.cps st1.pos == 0x21 then
          -- Secondary tag handle '!!suffix'
          let suffix = String.drop 1 rawSuffix
          in case lookupAssoc "!!" st0.tagHandles of
            Just prefix -> Right { value: prefix <> suffix, state: stAfter }
            Nothing -> Right { value: "tag:yaml.org,2002:" <> suffix, state: stAfter }
        else
          -- Check for named tag handle '!name!suffix'
          case String.indexOf (String.Pattern "!") rawSuffix of
            Just bangIdx ->
              let
                handle = "!" <> String.take (bangIdx + 1) rawSuffix
                suffix = String.drop (bangIdx + 1) rawSuffix
              in
                case lookupAssoc handle st0.tagHandles of
                  Just prefix -> Right { value: prefix <> suffix, state: stAfter }
                  Nothing -> Left (errAt st0 ("Undefined tag handle '" <> handle <> "'"))
            Nothing ->
              -- Primary tag handle '!suffix'
              case lookupAssoc "!" st0.tagHandles of
                Just prefix -> Right { value: prefix <> rawSuffix, state: stAfter }
                Nothing -> Right { value: "!" <> rawSuffix, state: stAfter }

registerAnchor :: Maybe String -> YamlValue -> ParserState -> ParserState
registerAnchor Nothing _ st = st
registerAnchor (Just name) val st =
  st { anchors = Array.cons (Tuple name val) st.anchors }

finalizeNode :: NodeProps -> Maybe String -> YamlValue -> ParserState -> PResult YamlValue
finalizeNode props rawScalar val st = do
  tagged <- case props.tag of
    Nothing -> Right val
    Just tag -> applyTag props.tagPos st.opts tag rawScalar val
  let st' = registerAnchor props.anchor tagged st
  Right { value: tagged, state: st' }

-- ---------------------------------------------------------------------------
-- Block Nodes
-- ---------------------------------------------------------------------------

-- | Parse a block node starting at the current cursor position.
-- | `parentIndent` is the 0-based column of the enclosing block collection (-1 at root).
-- | `allowMap` controls whether an implicit block mapping is allowed to start on this line
-- | (false for same-line mapping values like `a: b: c`, true for root/sequence items/next-line values).
parseBlockNode :: Int -> Boolean -> ParserState -> PResult YamlValue
parseBlockNode parentIndent inSameLineMapValue st0 = do
  stD <- enterDepth st0
  res <- parseBlockNodeInner parentIndent inSameLineMapValue stD
  Right (res { state = exitDepth res.state })

parseBlockNodeInner :: Int -> Boolean -> ParserState -> PResult YamlValue
parseBlockNodeInner parentIndent inSameLineMapValue st0 =
  let
    nodeIndent = st0.col - 1
    c = peek st0
  in
    if c == -1 then
      Right { value: YNull, state: st0 }
    else if c == 0x09 then
      Left (errAt st0 "Tab character cannot be used for indentation")
    -- Block sequence starting at nodeIndent (not allowed inline in same-line map value? Actually `a: - 1` is invalid in YAML 1.2!)
    else if isBlockSeqIndicator st0 && not (isDocStartMarker st0) then
      if inSameLineMapValue then
        Left (errAt st0 "Block sequence entries are not allowed on the same line as a mapping key")
      else
        parseBlockSequence nodeIndent st0
    -- Explicit block mapping key '? '
    else if isExplicitKeyIndicator st0 then
      if inSameLineMapValue then
        Left (errAt st0 "Explicit block mapping key '?' is not allowed on the same line as a mapping value")
      else
        parseBlockMapping nodeIndent st0
    -- Implicit block mapping starting on this line (check BEFORE consuming properties so `&a k: v` attaches `&a` to `k`, not to the map!)
    else if not inSameLineMapValue && isImplicitMapKeyLine st0 then
      parseBlockMapping nodeIndent st0
    -- Node with properties, alias, block scalar, flow collection, or scalar
    else
      parseBlockValueWithProps parentIndent inSameLineMapValue (emptyProps (currentPos st0)) st0

-- | Parse a block value that may begin with `&anchor` / `!tag` properties.
-- | Accepts `outerProps` carried from a preceding line so next-line tags retain raw scalar text.
parseBlockValueWithProps :: Int -> Boolean -> NodeProps -> ParserState -> PResult YamlValue
parseBlockValueWithProps parentIndent inSameLineMapValue outerProps st0 = do
  pr <- parseNodePropsOnto outerProps st0
  let props = pr.value
  let st1 = pr.state
  let c = peek st1
  -- Case A: alias '*name'
  if c == 0x2A then
    if isJust props.anchor || isJust props.tag then
      Left (errAt st1 "Aliases cannot have anchors or tags")
    else do
      ar <- parseAlias st1
      stEnd <- consumeBlockLineEnd ar.state
      Right { value: ar.value, state: stEnd }
  -- Case B: properties followed by end of line / comment -> value may be on next line!
  else if (isJust props.anchor || isJust props.tag) && (c == 0x0A || c == 0x23 || c == -1) then
    let
      stNext = skipBlankAndCommentLines (skipToAfterNewline st1)
      nextIndent = stNext.col - 1
    in
      if isEof stNext || isDocStartMarker stNext || isDocEndMarker stNext then
        finalizeNode props (Just "") YNull stNext
      else if peek stNext == 0x09 then
        Left (errAt stNext "Tab character cannot be used for indentation")
      else if nextIndent > parentIndent then
        -- Parse nested block collection or scalar while preserving `props` (and raw scalar text for tags)
        do
          stD <- enterDepth stNext
          res <-
            if isBlockSeqIndicator stD && not (isDocStartMarker stD) then do
              inner <- parseBlockSequence nextIndent stD
              finalizeNode props Nothing inner.value inner.state
            else if isExplicitKeyIndicator stD || isImplicitMapKeyLine stD then do
              inner <- parseBlockMapping nextIndent stD
              finalizeNode props Nothing inner.value inner.state
            else
              parseBlockValueWithProps parentIndent false props stD
          Right (res { state = exitDepth res.state })
      else if nextIndent == parentIndent && inSameLineMapValue && isBlockSeqIndicator stNext && not (isDocStartMarker stNext) then
        -- Anchor/tag on indentless sequence under mapping key: `a: &s\n- 1\n- 2`
        do
          inner <- parseBlockSequence nextIndent stNext
          finalizeNode props Nothing inner.value inner.state
      else
        -- Empty/null node with anchor/tag
        finalizeNode props (Just "") YNull stNext
  -- Case C: literal '|' or folded '>' block scalar
  else if c == 0x7C || c == 0x3E then do
    bs <- parseBlockScalar parentIndent st1
    finalizeNode props (Just bs.value) (YString bs.value) (skipBlankAndCommentLines bs.state)
  -- Case D: flow sequence '['
  else if c == 0x5B then do
    fs <- parseFlowSequence st1
    stEnd <- consumeBlockLineEnd fs.state
    finalizeNode props Nothing fs.value stEnd
  -- Case E: flow mapping '{'
  else if c == 0x7B then do
    fm <- parseFlowMapping st1
    stEnd <- consumeBlockLineEnd fm.state
    finalizeNode props Nothing fm.value stEnd
  -- Case F: double-quoted string '"'
  else if c == 0x22 then do
    dq <- parseDoubleQuoted st1.cps st1.len st1.pos st1.line st1.col
    let st2 = st1 { pos = dq.nextPos, line = dq.nextLine, col = dq.nextCol }
    stEnd <- consumeBlockLineEnd st2
    finalizeNode props (Just dq.value) (YString dq.value) stEnd
  -- Case G: single-quoted string '\''
  else if c == 0x27 then do
    sq <- parseSingleQuoted st1.cps st1.len st1.pos st1.line st1.col
    let st2 = st1 { pos = sq.nextPos, line = sq.nextLine, col = sq.nextCol }
    stEnd <- consumeBlockLineEnd st2
    finalizeNode props (Just sq.value) (YString sq.value) stEnd
  -- Case H: reserved/directive indicators '%', '@', or '`' cannot start plain scalar
  else if c == 0x25 || c == 0x40 || c == 0x60 then
    Left (errAt st1 ("Reserved indicator '" <> cpSingle c <> "' cannot start a plain scalar"))
  -- Case I: unexpected closing flow bracket/comma at start of block scalar
  else if c == 0x5D || c == 0x7D || c == 0x2C then
    Left (errAt st1 ("Unexpected flow indicator '" <> cpSingle c <> "' in block context"))
  -- Case J: plain scalar (possibly multiline!)
  else do
    ps <- parseBlockPlainScalar parentIndent inSameLineMapValue st1
    stEnd <- consumeBlockLineEnd ps.state
    let resolved = resolvePlainScalar st1.opts ps.value
    finalizeNode props (Just ps.value) resolved stEnd

-- | Validate that no unexpected tokens remain on the current line after an inline value
-- | in block context, consume the newline, and advance to the next content line.
consumeBlockLineEnd :: ParserState -> Either YamlError ParserState
consumeBlockLineEnd st0 =
  let
    st1 = skipToEndOfLine st0
  in
    if not (isEof st1) && peek st1 /= 0x0A then
      Left (errAt st1 "Unexpected trailing content on line")
    else
      let st2 = if peek st1 == 0x0A then advance st1 else st1
      in Right (skipBlankAndCommentLines st2)

-- ---------------------------------------------------------------------------
-- Aliases
-- ---------------------------------------------------------------------------

parseAlias :: ParserState -> PResult YamlValue
parseAlias st0 =
  let
    st1 = advance st0 -- skip '*'
    endIdx = scanAnchorName st1
    name = sliceCps st1.cps st1.pos endIdx
  in
    if name == "" then
      Left (errAt st0 "Empty alias name after '*'")
    else
      case lookupAssoc name st0.anchors of
        Nothing -> Left (errAt st0 ("Undefined alias '*" <> name <> "'"))
        Just val -> Right { value: val, state: advanceBy (endIdx - st1.pos) st1 }

-- ---------------------------------------------------------------------------
-- Block Sequences
-- ---------------------------------------------------------------------------

parseBlockSequence :: Int -> ParserState -> PResult YamlValue
parseBlockSequence seqIndent st0 = tailRec go { st: st0, acc: Nil }
  where
  go { st, acc } =
    let
      -- Current cursor is at '-' at column (seqIndent + 1)
      stAfterDash = advance st
      c = peek stAfterDash
    in
      -- Parse the item after '-'; by invariant itemRes.state is already at the next content line or EOF
      case parseSeqItem seqIndent stAfterDash c of
        Left err -> Done (Left err)
        Right itemRes ->
          let
            stNext = itemRes.state
            nextIndent = stNext.col - 1
            acc' = Cons itemRes.value acc
          in
            if isEof stNext || isDocStartMarker stNext || isDocEndMarker stNext then
              Done (Right { value: YSeq (Array.fromFoldable (List.reverse acc')), state: stNext })
            else if peek stNext == 0x09 then
              Done (Left (errAt stNext "Tab character cannot be used for indentation"))
            else if nextIndent < seqIndent then
              Done (Right { value: YSeq (Array.fromFoldable (List.reverse acc')), state: stNext })
            else if nextIndent > seqIndent then
              Done (Left (errAt stNext "Unexpected over-indentation in block sequence"))
            else if isBlockSeqIndicator stNext && not (isDocStartMarker stNext) then
              Loop { st: stNext, acc: acc' }
            else
              -- Same indent, not '-': ends indentless sequence under a mapping key
              Done (Right { value: YSeq (Array.fromFoldable (List.reverse acc')), state: stNext })

parseSeqItem :: Int -> ParserState -> Int -> PResult YamlValue
parseSeqItem seqIndent stAfterDash c
  | c == -1 = Right { value: YNull, state: stAfterDash }
  | c == 0x0A || c == 0x23 =
      let
        stNext = skipBlankAndCommentLines (skipToAfterNewline stAfterDash)
        nextIndent = stNext.col - 1
      in
        if isEof stNext || isDocStartMarker stNext || isDocEndMarker stNext then
          Right { value: YNull, state: stNext }
        else if peek stNext == 0x09 then
          Left (errAt stNext "Tab character cannot be used for indentation")
        else if nextIndent > seqIndent then
          parseBlockNode seqIndent false stNext
        else
          -- Empty sequence item (e.g. "-\n-")
          Right { value: YNull, state: stNext }
  | otherwise =
      -- Skip horizontal whitespace after '-'
      let
        stVal = skipInlineSpaces stAfterDash
        c2 = peek stVal
      in
        if c2 == -1 || c2 == 0x0A || c2 == 0x23 then
          parseSeqItem seqIndent stVal c2
        else if startsCompactBlockCollection stVal then
          case findFirstTabBetween stAfterDash stVal.pos of
            Just tabSt -> Left (errAt tabSt "Tab character cannot be used for indentation")
            Nothing -> parseBlockNode seqIndent false stVal
        else
          -- Compact notation allowed inside sequence item (- a: 1, - - nested, - val)
          parseBlockNode seqIndent false stVal

-- ---------------------------------------------------------------------------
-- Block Mappings
-- ---------------------------------------------------------------------------

parseBlockMapping :: Int -> ParserState -> PResult YamlValue
parseBlockMapping mapIndent st0 = tailRec go { st: st0, acc: Nil }
  where
  go { st, acc } =
    case parseBlockMapEntry mapIndent st of
      Left err -> Done (Left err)
      Right entryRes ->
        let
          stNext = entryRes.state
          nextIndent = stNext.col - 1
          acc' = Cons entryRes.value acc
        in
          if isEof stNext || isDocStartMarker stNext || isDocEndMarker stNext then
            Done (finalizeMap stNext acc')
          else if peek stNext == 0x09 then
            Done (Left (errAt stNext "Tab character cannot be used for indentation"))
          else if nextIndent < mapIndent then
            Done (finalizeMap stNext acc')
          else if nextIndent > mapIndent then
            Done (Left (errAt stNext "Unexpected over-indentation in block mapping"))
          else if isExplicitKeyIndicator stNext || isImplicitMapKeyLine stNext then
            Loop { st: stNext, acc: acc' }
          else
            Done (Left (errAt stNext ("Expected mapping key at column " <> show (mapIndent + 1))))

  finalizeMap stEnd revEntries =
    case resolveMapEntries stEnd.opts (Array.fromFoldable (List.reverse revEntries)) of
      Left err -> Left err
      Right pairs -> Right { value: YMap pairs, state: stEnd }

parseBlockMapEntry :: Int -> ParserState -> PResult RawMapEntry
parseBlockMapEntry mapIndent st0
  | isExplicitKeyIndicator st0 = parseExplicitBlockMapEntry mapIndent st0
  | otherwise = parseImplicitBlockMapEntry mapIndent st0

parseExplicitBlockMapEntry :: Int -> ParserState -> PResult RawMapEntry
parseExplicitBlockMapEntry mapIndent st0 = do
  let keyPos = currentPos st0
  let stAfterQ = advance st0 -- skip '?'
  let stQWs = skipInlineSpaces stAfterQ
  keyRes <-
    let c = peek stQWs
    in
      if c == -1 || c == 0x0A || c == 0x23 then
        let stNext = skipBlankAndCommentLines (skipToAfterNewline stQWs)
        in
          if not (isEof stNext) && (stNext.col - 1) > mapIndent then
            parseBlockNode mapIndent false stNext
          else
            Right { value: YNull, state: stNext }
      else if startsCompactBlockCollection stQWs then
        case findFirstTabBetween stAfterQ stQWs.pos of
          Just tabSt -> Left (errAt tabSt "Tab character cannot be used for indentation")
          Nothing -> parseBlockNode mapIndent false stQWs
      else
        parseBlockNode mapIndent false stQWs
  let stAfterKey = keyRes.state
  -- Check for matching ':' at mapIndent
  if not (isEof stAfterKey) && (stAfterKey.col - 1) == mapIndent && isBlockValueIndicator stAfterKey then do
    valRes <- parseMapValueAfterColon mapIndent (advance stAfterKey)
    Right { value: KeyValEntry keyPos keyRes.value valRes.value, state: valRes.state }
  else
    Right { value: KeyValEntry keyPos keyRes.value YNull, state: stAfterKey }

parseImplicitBlockMapEntry :: Int -> ParserState -> PResult RawMapEntry
parseImplicitBlockMapEntry mapIndent st0 = do
  let keyPos = currentPos st0
  keyInfo <- parseImplicitKey st0
  let st1 = skipInlineSpaces keyInfo.state
  if not (isBlockValueIndicator st1) then
    Left (errAt st1 "Expected ':' after mapping key")
  else do
    valRes <- parseMapValueAfterColon mapIndent (advance st1)
    let entry =
          if keyInfo.isPlain && keyInfo.value == YString "<<" then
            MergeEntry keyPos valRes.value
          else
            KeyValEntry keyPos keyInfo.value valRes.value
    Right { value: entry, state: valRes.state }

type KeyParseResult =
  { value :: YamlValue
  , isPlain :: Boolean
  , state :: ParserState
  }

parseImplicitKey :: ParserState -> Either YamlError KeyParseResult
parseImplicitKey st0 =
  -- Empty implicit key `: value`
  if isBlockValueIndicator st0 then
    Right { value: YNull, isPlain: true, state: st0 }
  else do
    pr <- parseNodeProps st0
    let props = pr.value
    let st1 = pr.state
    let c = peek st1
    if c == 0x2A then
      if isJust props.anchor || isJust props.tag then
        Left (errAt st1 "Aliases cannot have anchors or tags")
      else do
        ar <- parseAlias st1
        Right { value: ar.value, isPlain: false, state: ar.state }
    else if c == 0x22 then do
      dq <- parseDoubleQuoted st1.cps st1.len st1.pos st1.line st1.col
      let st2 = st1 { pos = dq.nextPos, line = dq.nextLine, col = dq.nextCol }
      fr <- finalizeNode props (Just dq.value) (YString dq.value) st2
      Right { value: fr.value, isPlain: false, state: fr.state }
    else if c == 0x27 then do
      sq <- parseSingleQuoted st1.cps st1.len st1.pos st1.line st1.col
      let st2 = st1 { pos = sq.nextPos, line = sq.nextLine, col = sq.nextCol }
      fr <- finalizeNode props (Just sq.value) (YString sq.value) st2
      Right { value: fr.value, isPlain: false, state: fr.state }
    else if c == 0x5B then do
      fs <- parseFlowSequence st1
      fr <- finalizeNode props Nothing fs.value fs.state
      Right { value: fr.value, isPlain: false, state: fr.state }
    else if c == 0x7B then do
      fm <- parseFlowMapping st1
      fr <- finalizeNode props Nothing fm.value fm.state
      Right { value: fr.value, isPlain: false, state: fr.state }
    else if isBlockValueIndicator st1 then do
      fr <- finalizeNode props (Just "") YNull st1
      Right { value: fr.value, isPlain: not (isJust props.tag), state: fr.state }
    else if isDisallowedPlainStart c then
      Left (errAt st1 ("Reserved indicator '" <> cpSingle c <> "' cannot start a plain scalar"))
    else do
      -- Plain single-line key up to ':' followed by sep
      let endIdx = scanPlainKeyEnd st1
      let raw = trimRightInline (sliceCps st1.cps st1.pos endIdx)
      let st2 = advanceBy (endIdx - st1.pos) st1
      let resolved = resolvePlainScalar st1.opts raw
      fr <- finalizeNode props (Just raw) resolved st2
      Right { value: fr.value, isPlain: not (isJust props.tag), state: fr.state }

parseMapValueAfterColon :: Int -> ParserState -> PResult YamlValue
parseMapValueAfterColon mapIndent stAfterColon =
  let
    stWs = skipInlineSpaces stAfterColon
    c = peek stWs
  in
    if c == -1 then
      Right { value: YNull, state: stWs }
    else if c == 0x0A || c == 0x23 then
      let
        stNext = skipBlankAndCommentLines (skipToAfterNewline stWs)
        nextIndent = stNext.col - 1
      in
        if isEof stNext || isDocStartMarker stNext || isDocEndMarker stNext then
          Right { value: YNull, state: stNext }
        else if peek stNext == 0x09 then
          Left (errAt stNext "Tab character cannot be used for indentation")
        else if nextIndent > mapIndent then
          parseBlockNode mapIndent false stNext
        else if nextIndent == mapIndent && isBlockSeqIndicator stNext && not (isDocStartMarker stNext) then
          -- YAML 1.2 indentless block sequence as mapping value
          parseBlockSequence nextIndent stNext
        else
          -- Next sibling key or dedent -> value is null
          Right { value: YNull, state: stNext }
    else
      -- Value starts on the same line after ':'
      parseBlockNode mapIndent true stWs

-- ---------------------------------------------------------------------------
-- Merge Keys & Duplicate Keys
-- ---------------------------------------------------------------------------

resolveMapEntries :: ParseOptions -> Array RawMapEntry -> Either YamlError (Array (Tuple YamlValue YamlValue))
resolveMapEntries opts entries =
  if not opts.allowDuplicateKeys && not (hasMergeEntry entries) then
    resolveSimpleEntries entries
  else do
    -- Pass 1: collect explicit keys (validating duplicates if strict)
    explicitKeys <- collectExplicitKeys opts entries
    -- Pass 2: assemble output pairs in order, expanding merge keys while letting
    -- explicit keys always win and earlier merged keys win over later merged keys.
    assemblePairs opts explicitKeys entries

hasMergeEntry :: Array RawMapEntry -> Boolean
hasMergeEntry entries = tailRec go 0
  where
  len = Array.length entries
  go i
    | i >= len = Done false
    | otherwise = case unsafePartial (Array.unsafeIndex entries i) of
        MergeEntry _ _ -> Done true
        KeyValEntry _ _ _ -> Loop (i + 1)

resolveSimpleEntries :: Array RawMapEntry -> Either YamlError (Array (Tuple YamlValue YamlValue))
resolveSimpleEntries entries =
  let len = Array.length entries
  in
    ST.run do
      out <- STArray.new
      errRef <- STRef.new (Nothing :: Maybe YamlError)
      ST.for 0 len \i -> do
        e <- STRef.read errRef
        case e of
          Just _ -> pure unit
          Nothing -> case unsafePartial (Array.unsafeIndex entries i) of
            KeyValEntry pos k v -> do
              dup <- stContainsPairKey k out
              if dup then
                void (STRef.write (Just (YamlError { pos, message: "Duplicate mapping key: " <> show k })) errRef)
              else
                void (STArray.push (Tuple k v) out)
            MergeEntry _ _ -> pure unit
      e <- STRef.read errRef
      case e of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

collectExplicitKeys :: ParseOptions -> Array RawMapEntry -> Either YamlError (Array YamlValue)
collectExplicitKeys opts entries =
  let len = Array.length entries
  in
    ST.run do
      out <- STArray.new
      errRef <- STRef.new (Nothing :: Maybe YamlError)
      ST.for 0 len \i -> do
        e <- STRef.read errRef
        case e of
          Just _ -> pure unit
          Nothing -> case unsafePartial (Array.unsafeIndex entries i) of
            KeyValEntry pos k _ ->
              if not opts.allowDuplicateKeys then do
                dup <- stContainsKey k out
                if dup then
                  void (STRef.write (Just (YamlError { pos, message: "Duplicate mapping key: " <> show k })) errRef)
                else
                  void (STArray.push k out)
              else
                void (STArray.push k out)
            MergeEntry _ _ -> pure unit
      e <- STRef.read errRef
      case e of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

assemblePairs :: ParseOptions -> Array YamlValue -> Array RawMapEntry -> Either YamlError (Array (Tuple YamlValue YamlValue))
assemblePairs opts explicitKeys entries =
  let len = Array.length entries
  in
    ST.run do
      out <- STArray.new
      errRef <- STRef.new (Nothing :: Maybe YamlError)
      ST.for 0 len \i -> do
        e <- STRef.read errRef
        case e of
          Just _ -> pure unit
          Nothing -> case unsafePartial (Array.unsafeIndex entries i) of
            KeyValEntry _ k v ->
              if opts.allowDuplicateKeys then do
                mbIdx <- stFindPairIndex k out
                case mbIdx of
                  Nothing -> void (STArray.push (Tuple k v) out)
                  Just idx -> void (STArray.poke idx (Tuple k v) out)
              else
                void (STArray.push (Tuple k v) out)
            MergeEntry pos mval ->
              case extractMergeMaps pos mval of
                Left err -> void (STRef.write (Just err) errRef)
                Right mergePairs -> do
                  let mlen = Array.length mergePairs
                  ST.for 0 mlen \j -> do
                    let pair@(Tuple mk _) = unsafePartial (Array.unsafeIndex mergePairs j)
                    if containsKey mk explicitKeys then pure unit
                    else do
                      seen <- stContainsPairKey mk out
                      unless seen (void (STArray.push pair out))
      e <- STRef.read errRef
      case e of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

extractMergeMaps :: SourcePos -> YamlValue -> Either YamlError (Array (Tuple YamlValue YamlValue))
extractMergeMaps pos = case _ of
  YMap pairs -> Right pairs
  YSeq items -> tailRec go { i: 0, acc: [] }
    where
    len = Array.length items
    go { i, acc }
      | i >= len = Done (Right acc)
      | otherwise = case unsafePartial (Array.unsafeIndex items i) of
          YMap pairs -> Loop { i: i + 1, acc: acc <> pairs }
          _ -> Done (Left (YamlError { pos, message: "Merge key '<<' sequence must contain only mappings" }))
  _ -> Left (YamlError { pos, message: "Merge key '<<' value must be a mapping or sequence of mappings" })

containsKey :: YamlValue -> Array YamlValue -> Boolean
containsKey k xs = tailRec go 0
  where
  len = Array.length xs
  go i
    | i >= len = Done false
    | otherwise =
        if deepEq k (unsafePartial (Array.unsafeIndex xs i)) then Done true else Loop (i + 1)

stContainsKey :: forall r. YamlValue -> STArray.STArray r YamlValue -> ST.ST r Boolean
stContainsKey k arr = do
  len <- STArray.length arr
  idxRef <- STRef.new 0
  foundRef <- STRef.new false
  ST.while
    ( do
        i <- STRef.read idxRef
        f <- STRef.read foundRef
        pure (i < len && not f)
    )
    do
      i <- STRef.read idxRef
      mb <- STArray.peek i arr
      case mb of
        Just x | deepEq k x -> void (STRef.write true foundRef)
        _ -> pure unit
      void (STRef.write (i + 1) idxRef)
  STRef.read foundRef

stContainsPairKey :: forall r. YamlValue -> STArray.STArray r (Tuple YamlValue YamlValue) -> ST.ST r Boolean
stContainsPairKey k arr = do
  mb <- stFindPairIndex k arr
  pure (isJust mb)

stFindPairIndex :: forall r. YamlValue -> STArray.STArray r (Tuple YamlValue YamlValue) -> ST.ST r (Maybe Int)
stFindPairIndex k arr = do
  len <- STArray.length arr
  idxRef <- STRef.new 0
  foundRef <- STRef.new (Nothing :: Maybe Int)
  ST.while
    ( do
        i <- STRef.read idxRef
        f <- STRef.read foundRef
        pure (i < len && not (isJust f))
    )
    do
      i <- STRef.read idxRef
      mb <- STArray.peek i arr
      case mb of
        Just (Tuple x _) | deepEq k x -> void (STRef.write (Just i) foundRef)
        _ -> pure unit
      void (STRef.write (i + 1) idxRef)
  STRef.read foundRef

-- ---------------------------------------------------------------------------
-- Block Scalars (| Literal and > Folded)
-- ---------------------------------------------------------------------------

parseBlockScalar :: Int -> ParserState -> PResult String
parseBlockScalar parentIndent st0 = do
  let isFolded = peek st0 == 0x3E
  let st1 = advance st0
  hdr <- parseBlockScalarHeader st1
  let baseIndent = max parentIndent 0
  let explicitIndent = map (\m -> baseIndent + m) hdr.indentHint
  let stBody = hdr.state
  collected <- collectBlockScalarLines parentIndent explicitIndent stBody
  let rendered = renderBlockScalar isFolded hdr.chomping collected.lines collected.hadFinalNewline
  Right { value: rendered, state: collected.state }

parseBlockScalarHeader :: ParserState -> Either YamlError { chomping :: Chomping, indentHint :: Maybe Int, state :: ParserState }
parseBlockScalarHeader st0 = go Nothing Nothing st0
  where
  go chompOpt indentOpt st =
    let c = peek st
    in
      if c == 0x2D then -- '-'
        case chompOpt of
          Just _ -> Left (errAt st "Duplicate chomping indicator in block scalar header")
          Nothing -> go (Just Strip) indentOpt (advance st)
      else if c == 0x2B then -- '+'
        case chompOpt of
          Just _ -> Left (errAt st "Duplicate chomping indicator in block scalar header")
          Nothing -> go (Just Keep) indentOpt (advance st)
      else if c >= 0x31 && c <= 0x39 then -- '1'..'9'
        case indentOpt of
          Just _ -> Left (errAt st "Duplicate indentation indicator in block scalar header")
          Nothing -> go chompOpt (Just (c - 0x30)) (advance st)
      else if c == 0x30 then
        Left (errAt st "Block scalar indentation indicator cannot be '0'")
      else
        let
          stWs = skipInlineSpaces st
          c2 = peek stWs
        in
          if c2 == -1 then
            Right { chomping: fromMaybe Clip chompOpt, indentHint: indentOpt, state: stWs }
          else if c2 == 0x0A then
            Right { chomping: fromMaybe Clip chompOpt, indentHint: indentOpt, state: advance stWs }
          else if c2 == 0x23 then
            -- Comment must be preceded by whitespace if there were no spaces? Wait: YAML 1.2 requires space before '#'
            if stWs.pos == st.pos then
              Left (errAt stWs "Expected whitespace before '#' comment in block scalar header")
            else
              Right { chomping: fromMaybe Clip chompOpt, indentHint: indentOpt, state: skipToAfterNewline stWs }
          else
            Left (errAt stWs ("Invalid character in block scalar header: '" <> cpSingle c2 <> "'"))

type RawScanLine =
  { spaces :: Int
  , contentStart :: Int
  , lineEnd :: Int
  , hasNewline :: Boolean
  , isAllSpaces :: Boolean
  , nextState :: ParserState
  , startState :: ParserState
  }

scanOneRawLine :: ParserState -> RawScanLine
scanOneRawLine st0 =
  let
    spEnd = scanSpaces st0.cps st0.len st0.pos
    spaces = spEnd - st0.pos
    lineEnd = scanToNewline st0.cps st0.len spEnd
    hasNl = lineEnd < st0.len && cpCodeAt st0.cps lineEnd == 0x0A
    nextSt =
      if hasNl then
        st0 { pos = lineEnd + 1, line = st0.line + 1, col = 1 }
      else
        st0 { pos = lineEnd, col = st0.col + (lineEnd - st0.pos) }
  in
    { spaces
    , contentStart: spEnd
    , lineEnd
    , hasNewline: hasNl
    , isAllSpaces: spEnd == lineEnd
    , nextState: nextSt
    , startState: st0
    }

collectBlockScalarLines
  :: Int
  -> Maybe Int
  -> ParserState
  -> Either YamlError { lines :: Array BlockLine, hadFinalNewline :: Boolean, state :: ParserState }
collectBlockScalarLines parentIndent explicitIndent st0 =
  case explicitIndent of
    Just ci ->
      Right (collectWithIndent ci st0 Nil false)
    Nothing ->
      detectThenCollect st0 Nil 0 false
  where
  detectThenCollect stStart leadingStart maxStart lastHadNlStart =
    tailRec go { st: stStart, leadingEmpties: leadingStart, maxEmptySpaces: maxStart, lastHadNl: lastHadNlStart }
    where
    go { st, leadingEmpties, maxEmptySpaces, lastHadNl } =
      if isEof st || isDocStartMarker st || isDocEndMarker st then
        Done (Right
          { lines: Array.fromFoldable (List.reverse leadingEmpties)
          , hadFinalNewline: lastHadNl
          , state: st
          })
      else
        let
          ln = scanOneRawLine st
        in
          if ln.isAllSpaces then
            let
              nextMax = max maxEmptySpaces ln.spaces
            in
              Loop { st: ln.nextState, leadingEmpties: Cons BEmpty leadingEmpties, maxEmptySpaces: nextMax, lastHadNl: ln.hasNewline }
          else if ln.spaces <= parentIndent then
            -- First non-empty line is dedented to or past parent -> block scalar is empty!
            Done (Right
              { lines: Array.fromFoldable (List.reverse leadingEmpties)
              , hadFinalNewline: lastHadNl
              , state: st
              })
          else if maxEmptySpaces > ln.spaces then
            Done (Left (errAt ln.startState "Leading empty line has more spaces than first content line of block scalar"))
          else
            let
              ci = ln.spaces
              firstLine = classifyBlockLine st.cps ci ln
            in
              Done (Right (collectWithIndent ci ln.nextState (Cons firstLine leadingEmpties) ln.hasNewline))

  collectWithIndent ci stStart accStart lastHadNlStart =
    tailRec go { st: stStart, acc: accStart, lastHadNl: lastHadNlStart }
    where
    go { st, acc, lastHadNl } =
      if isEof st || isDocStartMarker st || isDocEndMarker st then
        Done
          { lines: Array.fromFoldable (List.reverse acc)
          , hadFinalNewline: lastHadNl
          , state: st
          }
      else
        let
          ln = scanOneRawLine st
        in
          if ln.isAllSpaces then
            let
              entry =
                if ln.spaces > ci then
                  BMoreIndented (repeatStr (ln.spaces - ci) " ")
                else
                  BEmpty
            in
              Loop { st: ln.nextState, acc: Cons entry acc, lastHadNl: ln.hasNewline }
          else if ln.spaces < ci then
            Done
              { lines: Array.fromFoldable (List.reverse acc)
              , hadFinalNewline: lastHadNl
              , state: st
              }
          else
            let
              entry = classifyBlockLine st.cps ci ln
            in
              Loop { st: ln.nextState, acc: Cons entry acc, lastHadNl: ln.hasNewline }

classifyBlockLine :: Array CP.CodePoint -> Int -> RawScanLine -> BlockLine
classifyBlockLine cps ci ln =
  let
    sliceStart = ln.startState.pos + ci
    text = sliceCps cps sliceStart ln.lineEnd
    firstCode = if sliceStart < ln.lineEnd then cpCodeAt cps sliceStart else -1
  in
    if firstCode == 0x20 || firstCode == 0x09 then
      BMoreIndented text
    else
      BNormal text

renderBlockScalar :: Boolean -> Chomping -> Array BlockLine -> Boolean -> String
renderBlockScalar isFolded chomping lines hadFinalNewline =
  let
    total = Array.length lines
    lastContentIdx = findLastContentLine lines (total - 1)
  in
    case lastContentIdx of
      Nothing ->
        -- Scalar has only empty lines (or 0 lines); YAML 1.2 section 8.1.1.2:
        -- only lines terminated by an actual line break contribute trailing '\n'.
        case chomping of
          Strip -> ""
          Clip -> ""
          Keep ->
            let nlCount = if hadFinalNewline then total else max 0 (total - 1)
            in repeatStr nlCount "\n"
      Just lastIdx ->
        let
          trailingEmpties = total - 1 - lastIdx
          actualTrailingNls = trailingEmpties + (if hadFinalNewline then 1 else 0)
          body =
            if isFolded then renderFoldedBody lines lastIdx
            else renderLiteralBody lines lastIdx
          tailStr = case chomping of
            Strip -> ""
            Clip -> if actualTrailingNls > 0 then "\n" else ""
            Keep -> repeatStr actualTrailingNls "\n"
        in
          body <> tailStr

findLastContentLine :: Array BlockLine -> Int -> Maybe Int
findLastContentLine lines startIdx = tailRec go startIdx
  where
  go i
    | i < 0 = Done Nothing
    | otherwise = case Array.index lines i of
        Just BEmpty -> Loop (i - 1)
        Just _ -> Done (Just i)
        Nothing -> Done Nothing

renderLiteralBody :: Array BlockLine -> Int -> String
renderLiteralBody lines lastIdx =
  ST.run do
    out <- STArray.new
    ST.for 0 (lastIdx + 1) \i -> do
      when (i > 0) (void (STArray.push "\n" out))
      case Array.index lines i of
        Just (BNormal s) -> void (STArray.push s out)
        Just (BMoreIndented s) -> void (STArray.push s out)
        _ -> pure unit
    arr <- STArray.unsafeFreeze out
    pure (String.joinWith "" arr)

renderFoldedBody :: Array BlockLine -> Int -> String
renderFoldedBody lines lastIdx =
  ST.run do
    out <- STArray.new
    prevKindRef <- STRef.new 0
    emptyRef <- STRef.new 0
    ST.for 0 (lastIdx + 1) \i ->
      case Array.index lines i of
        Just BEmpty ->
          void (STRef.modify (_ + 1) emptyRef)
        Just (BNormal s) -> do
          prevKind <- STRef.read prevKindRef
          emptyCount <- STRef.read emptyRef
          if prevKind == 0 then
            when (emptyCount > 0) (void (STArray.push (repeatStr emptyCount "\n") out))
          else if prevKind == 1 then
            if emptyCount == 0 then void (STArray.push " " out)
            else void (STArray.push (repeatStr emptyCount "\n") out)
          else
            void (STArray.push (repeatStr (1 + emptyCount) "\n") out)
          _ <- STArray.push s out
          _ <- STRef.write 1 prevKindRef
          void (STRef.write 0 emptyRef)
        Just (BMoreIndented s) -> do
          prevKind <- STRef.read prevKindRef
          emptyCount <- STRef.read emptyRef
          if prevKind == 0 then
            when (emptyCount > 0) (void (STArray.push (repeatStr emptyCount "\n") out))
          else
            void (STArray.push (repeatStr (1 + emptyCount) "\n") out)
          _ <- STArray.push s out
          _ <- STRef.write 2 prevKindRef
          void (STRef.write 0 emptyRef)
        Nothing -> pure unit
    arr <- STArray.unsafeFreeze out
    pure (String.joinWith "" arr)

-- ---------------------------------------------------------------------------
-- Block Plain Scalars (including multiline folding)
-- ---------------------------------------------------------------------------

parseBlockPlainScalar :: Int -> Boolean -> ParserState -> PResult String
parseBlockPlainScalar parentIndent inSameLineMapValue st0 = do
  firstSeg <- scanBlockPlainLine inSameLineMapValue st0
  let minContIndent = parentIndent + 1
  tailRec (go minContIndent) { st: firstSeg.state, revSegs: Cons firstSeg.value Nil }
  where
  go minContIndent { st, revSegs } =
    if peek st /= 0x0A then
      Done (Right { value: foldMultilineSegments (Array.fromFoldable (List.reverse revSegs)), state: st })
    else
      -- Look ahead over blank lines to see if plain scalar continues
      case lookAheadPlainContinuation st minContIndent of
        Nothing ->
          -- Ends before newline
          Done (Right { value: foldMultilineSegments (Array.fromFoldable (List.reverse revSegs)), state: st })
        Just cont ->
          case scanBlockPlainLine true cont.state of
            Left err -> Done (Left err)
            Right seg ->
              let withEmpties = prependEmpties cont.emptyLines revSegs
              in Loop { st: seg.state, revSegs: Cons seg.value withEmpties }

prependEmpties :: Int -> List String -> List String
prependEmpties count xs0 = tailRec go { n: count, xs: xs0 }
  where
  go { n, xs }
    | n <= 0 = Done xs
    | otherwise = Loop { n: n - 1, xs: Cons "" xs }

scanBlockPlainLine :: Boolean -> ParserState -> PResult String
scanBlockPlainLine forbidColon st0 = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done (finish i)
    | otherwise =
        let c = cpCodeAt st0.cps i
        in
          if c == 0x0A then Done (finish i)
          else if c == 0x23 && i > st0.pos && isSpaceOrTab (cpCodeAt st0.cps (i - 1)) then
            Done (finish i)
          else if c == 0x3A && isPlainColonSep st0.cps st0.len i then
            if forbidColon then
              Done (Left (errAt (advanceBy (i - st0.pos) st0) "Mapping values are not allowed in this context"))
            else
              Done (finish i)
          else
            Loop (i + 1)

  finish endIdx =
    let
      raw = trimRightInline (sliceCps st0.cps st0.pos endIdx)
      st1 = advanceBy (endIdx - st0.pos) st0
    in
      Right { value: raw, state: st1 }

lookAheadPlainContinuation :: ParserState -> Int -> Maybe { emptyLines :: Int, state :: ParserState }
lookAheadPlainContinuation stNl minContIndent =
  tailRec go { st: advance stNl, empties: 0 }
  where
  go { st, empties } =
    if isEof st || isDocStartMarker st || isDocEndMarker st then
      Done Nothing
    else
      let
        spEnd = scanSpaces st.cps st.len st.pos
        spaces = spEnd - st.pos
        stContent = advanceBy spaces st
        c = peek stContent
      in
        if c == -1 then Done Nothing
        else if c == 0x0A then
          Loop { st: advance stContent, empties: empties + 1 }
        else if c == 0x09 then
          -- Blank line with tabs? Skip if blank, else stop
          let stWs = skipInlineSpaces stContent
          in if peek stWs == 0x0A then Loop { st: advance stWs, empties: empties + 1 } else Done Nothing
        else if c == 0x23 then
          -- Comment line terminates plain scalar
          Done Nothing
        else if spaces < minContIndent then
          Done Nothing
        else if isBlockSeqIndicator stContent || isExplicitKeyIndicator stContent then
          Done Nothing
        else
          Done (Just { emptyLines: empties, state: stContent })

-- ---------------------------------------------------------------------------
-- Flow Collections ([ ... ] and { ... })
-- ---------------------------------------------------------------------------

parseFlowSequence :: ParserState -> PResult YamlValue
parseFlowSequence st0 = do
  stD <- enterDepth st0
  let st1 = advance stD -- consume '['
  let openPos = currentPos st0
  res <- tailRec (go openPos) { st: st1, acc: Nil }
  Right (res { state = exitDepth res.state })
  where
  go openPos { st, acc } = case skipFlowWhitespace st of
    Left err -> Done (Left err)
    Right st1 ->
      let c = peek st1
      in
        if c == -1 then
          Done (Left (YamlError { pos: openPos, message: "Unterminated flow sequence '['" }))
        else if c == 0x5D then
          Done (Right { value: YSeq (Array.fromFoldable (List.reverse acc)), state: advance st1 })
        else case parseFlowSeqEntry st1 of
          Left err -> Done (Left err)
          Right itemRes -> case skipFlowWhitespace itemRes.state of
            Left err -> Done (Left err)
            Right st2 ->
              let c2 = peek st2
              in
                if c2 == 0x2C then
                  Loop { st: advance st2, acc: Cons itemRes.value acc }
                else if c2 == 0x5D then
                  Done (Right { value: YSeq (Array.fromFoldable (List.reverse (Cons itemRes.value acc))), state: advance st2 })
                else if c2 == -1 then
                  Done (Left (YamlError { pos: openPos, message: "Unterminated flow sequence '['" }))
                else
                  Done (Left (errAt st2 "Expected ',' or ']' in flow sequence"))

parseFlowSeqEntry :: ParserState -> PResult YamlValue
parseFlowSeqEntry st0 =
  -- Explicit '?' single-pair mapping inside flow sequence
  if isFlowExplicitKeyIndicator st0 then do
    let st1 = advance st0
    st2 <- skipFlowWhitespace st1
    keyInfo <- parseFlowNode st2
    st3 <- skipFlowWhitespace keyInfo.state
    if isFlowColonIndicator keyInfo.wasQuotedOrFlow st3 then do
      st4 <- skipFlowWhitespace (advance st3)
      if peek st4 == 0x2C || peek st4 == 0x5D then
        Right { value: YMap [ Tuple keyInfo.value YNull ], state: st4 }
      else do
        valInfo <- parseFlowNode st4
        Right { value: YMap [ Tuple keyInfo.value valInfo.value ], state: valInfo.state }
    else
      Right { value: YMap [ Tuple keyInfo.value YNull ], state: st3 }
  else do
    let keyStartLine = st0.line
    nodeInfo <- parseFlowNode st0
    st1 <- skipFlowWhitespace nodeInfo.state
    -- Compact single-pair mapping in flow sequence: `[a: 1, b: 2]`
    if isFlowColonIndicator nodeInfo.wasQuotedOrFlow st1 then
      if st1.line /= keyStartLine then
        Left (errAt st1 "Multiline implicit mapping keys are not allowed in flow collections")
      else do
        st2 <- skipFlowWhitespace (advance st1)
        if peek st2 == 0x2C || peek st2 == 0x5D then
          Right { value: YMap [ Tuple nodeInfo.value YNull ], state: st2 }
        else do
          valInfo <- parseFlowNode st2
          Right { value: YMap [ Tuple nodeInfo.value valInfo.value ], state: valInfo.state }
    else
      Right { value: nodeInfo.value, state: nodeInfo.state }

parseFlowMapping :: ParserState -> PResult YamlValue
parseFlowMapping st0 = do
  stD <- enterDepth st0
  let st1 = advance stD -- consume '{'
  let openPos = currentPos st0
  res <- tailRec (go openPos) { st: st1, acc: Nil }
  Right (res { state = exitDepth res.state })
  where
  go openPos { st, acc } = case skipFlowWhitespace st of
    Left err -> Done (Left err)
    Right st1 ->
      let c = peek st1
      in
        if c == -1 then
          Done (Left (YamlError { pos: openPos, message: "Unterminated flow mapping '{'" }))
        else if c == 0x7D then
          Done (case resolveMapEntries st1.opts (Array.fromFoldable (List.reverse acc)) of
            Left err -> Left err
            Right pairs -> Right { value: YMap pairs, state: advance st1 })
        else case parseFlowMapEntry st1 of
          Left err -> Done (Left err)
          Right entryRes -> case skipFlowWhitespace entryRes.state of
            Left err -> Done (Left err)
            Right st2 ->
              let c2 = peek st2
              in
                if c2 == 0x2C then
                  Loop { st: advance st2, acc: Cons entryRes.value acc }
                else if c2 == 0x7D then
                  Done (case resolveMapEntries st2.opts (Array.fromFoldable (List.reverse (Cons entryRes.value acc))) of
                    Left err -> Left err
                    Right pairs -> Right { value: YMap pairs, state: advance st2 })
                else if c2 == -1 then
                  Done (Left (YamlError { pos: openPos, message: "Unterminated flow mapping '{'" }))
                else
                  Done (Left (errAt st2 "Expected ',' or '}' in flow mapping"))

parseFlowMapEntry :: ParserState -> PResult RawMapEntry
parseFlowMapEntry st0 = do
  let entryPos = currentPos st0
  let isExplicit = isFlowExplicitKeyIndicator st0
  stStart <-
    if isExplicit then skipFlowWhitespace (advance st0)
    else Right st0
  let c = peek stStart
  -- Empty key `{ : value }` or `{ ? : value }`
  if isFlowColonIndicator false stStart then do
    stAfterColon <- skipFlowWhitespace (advance stStart)
    if peek stAfterColon == 0x2C || peek stAfterColon == 0x7D then
      Right { value: KeyValEntry entryPos YNull YNull, state: stAfterColon }
    else do
      valInfo <- parseFlowNode stAfterColon
      Right { value: KeyValEntry entryPos YNull valInfo.value, state: valInfo.state }
  else if c == 0x2C || c == 0x7D then
    if isExplicit then
      -- Explicit empty key `{ ? }` or `{ ? , ... }`
      Right { value: KeyValEntry entryPos YNull YNull, state: stStart }
    else
      Left (errAt stStart "Unexpected empty entry in flow mapping")
  else do
    let keyStartLine = stStart.line
    keyInfo <- parseFlowNode stStart
    st1 <- skipFlowWhitespace keyInfo.state
    if isFlowColonIndicator keyInfo.wasQuotedOrFlow st1 then
      if not isExplicit && st1.line /= keyStartLine then
        Left (errAt st1 "Multiline implicit mapping keys are not allowed in flow collections")
      else do
        st2 <- skipFlowWhitespace (advance st1)
        let c2 = peek st2
        val <-
          if c2 == 0x2C || c2 == 0x7D then
            Right { value: YNull, state: st2 }
          else do
            vi <- parseFlowNode st2
            Right { value: vi.value, state: vi.state }
        let entry =
              if keyInfo.isPlain && keyInfo.value == YString "<<" then
                MergeEntry entryPos val.value
              else
                KeyValEntry entryPos keyInfo.value val.value
        Right { value: entry, state: val.state }
    else if peek st1 == 0x2C || peek st1 == 0x7D then
      -- Implicit null value `{a, b}`
      Right { value: KeyValEntry entryPos keyInfo.value YNull, state: st1 }
    else
      Left (errAt st1 "Expected ':' or ',' or '}' after flow mapping key")

type FlowNodeResult =
  { value :: YamlValue
  , isPlain :: Boolean
  , wasQuotedOrFlow :: Boolean
  , state :: ParserState
  }

parseFlowNode :: ParserState -> Either YamlError FlowNodeResult
parseFlowNode st0 = do
  pr <- parseNodeProps st0
  let props = pr.value
  st1 <- skipFlowWhitespace pr.state
  let c = peek st1
  if c == 0x2A then
    if isJust props.anchor || isJust props.tag then
      Left (errAt st1 "Aliases cannot have anchors or tags")
    else do
      ar <- parseAlias st1
      Right { value: ar.value, isPlain: false, wasQuotedOrFlow: false, state: ar.state }
  else if c == 0x5B then do
    fs <- parseFlowSequence st1
    fr <- finalizeNode props Nothing fs.value fs.state
    Right { value: fr.value, isPlain: false, wasQuotedOrFlow: true, state: fr.state }
  else if c == 0x7B then do
    fm <- parseFlowMapping st1
    fr <- finalizeNode props Nothing fm.value fm.state
    Right { value: fr.value, isPlain: false, wasQuotedOrFlow: true, state: fr.state }
  else if c == 0x22 then do
    dq <- parseDoubleQuoted st1.cps st1.len st1.pos st1.line st1.col
    let st2 = st1 { pos = dq.nextPos, line = dq.nextLine, col = dq.nextCol }
    fr <- finalizeNode props (Just dq.value) (YString dq.value) st2
    Right { value: fr.value, isPlain: false, wasQuotedOrFlow: true, state: fr.state }
  else if c == 0x27 then do
    sq <- parseSingleQuoted st1.cps st1.len st1.pos st1.line st1.col
    let st2 = st1 { pos = sq.nextPos, line = sq.nextLine, col = sq.nextCol }
    fr <- finalizeNode props (Just sq.value) (YString sq.value) st2
    Right { value: fr.value, isPlain: false, wasQuotedOrFlow: true, state: fr.state }
  else if c == 0x2C || c == 0x5D || c == 0x7D then
    if isJust props.anchor || isJust props.tag then do
      fr <- finalizeNode props (Just "") YNull st1
      Right { value: fr.value, isPlain: false, wasQuotedOrFlow: false, state: fr.state }
    else
      Left (errAt st1 ("Unexpected '" <> cpSingle c <> "' where a flow value was expected"))
  else if c == 0x25 || c == 0x40 || c == 0x60 || c == 0x7C || c == 0x3E then
    Left (errAt st1 ("Reserved indicator '" <> cpSingle c <> "' cannot start a plain scalar"))
  else do
    ps <- parseFlowPlainScalar st1
    let resolved = resolvePlainScalar st1.opts ps.value
    fr <- finalizeNode props (Just ps.value) resolved ps.state
    Right { value: fr.value, isPlain: not (isJust props.tag), wasQuotedOrFlow: false, state: fr.state }

parseFlowPlainScalar :: ParserState -> PResult String
parseFlowPlainScalar st0 = tailRec go { st: st0, revSegs: Nil }
  where
  go { st, revSegs } =
    let
      endIdx = scanFlowPlainSegmentEnd st
      seg = trimRightInline (sliceCps st.cps st.pos endIdx)
      st1 = advanceBy (endIdx - st.pos) st
      revSegs' = Cons seg revSegs
    in
      if peek st1 == 0x0A then
        -- Check if plain scalar continues on subsequent line in flow context
        case lookAheadFlowPlainContinuation st1 of
          Nothing ->
            Done (Right { value: foldMultilineSegments (Array.fromFoldable (List.reverse revSegs')), state: st1 })
          Just cont ->
            Loop { st: cont.state, revSegs: prependEmpties cont.emptyLines revSegs' }
      else
        Done (Right { value: foldMultilineSegments (Array.fromFoldable (List.reverse revSegs')), state: st1 })

scanFlowPlainSegmentEnd :: ParserState -> Int
scanFlowPlainSegmentEnd st0 = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done i
    | otherwise =
        let c = cpCodeAt st0.cps i
        in
          if c == 0x0A || isFlowIndicator c then Done i
          else if c == 0x23 && i > st0.pos && isSpaceOrTab (cpCodeAt st0.cps (i - 1)) then Done i
          else if c == 0x3A && isFlowColonSep st0.cps st0.len i then Done i
          else Loop (i + 1)

lookAheadFlowPlainContinuation :: ParserState -> Maybe { emptyLines :: Int, state :: ParserState }
lookAheadFlowPlainContinuation stNl = tailRec go { st: advance stNl, empties: 0 }
  where
  go { st, empties } =
    if isEof st || isDocStartMarker st || isDocEndMarker st then Done Nothing
    else
      let
        stWs = skipInlineSpaces st
        c = peek stWs
      in
        if c == -1 || c == 0x23 || isFlowIndicator c then Done Nothing
        else if c == 0x0A then Loop { st: advance stWs, empties: empties + 1 }
        else if c == 0x3A && isFlowColonSep stWs.cps stWs.len stWs.pos then Done Nothing
        else Done (Just { emptyLines: empties, state: stWs })

skipFlowWhitespace :: ParserState -> Either YamlError ParserState
skipFlowWhitespace st0 = tailRec go st0
  where
  go st =
    let c = peek st
    in
      if c == 0x20 || c == 0x09 then Loop (advance st)
      else if c == 0x0A then
        let stNext = advance st
        in
          if isDocStartMarker stNext || isDocEndMarker stNext then
            Done (Left (errAt stNext "Unexpected document marker inside unclosed flow collection"))
          else
            Loop stNext
      else if c == 0x23 then
        Loop (skipCommentToNewline st)
      else
        Done (Right st)

-- ---------------------------------------------------------------------------
-- Implicit Mapping Key Lookahead (Immutable, Zero-Mutation)
-- ---------------------------------------------------------------------------

-- | Determine whether the current line starts an implicit block mapping entry (`key: ...`).
isImplicitMapKeyLine :: ParserState -> Boolean
isImplicitMapKeyLine st0 =
  if isBlockValueIndicator st0 then true
  else
    let
      -- Skip optional properties (&anchor / !tag) on the same line
      st1 = skipPropsOnSameLine st0
      c = peek st1
    in
      if c == -1 || c == 0x0A || c == 0x23 then false
      else if isBlockValueIndicator st1 then true
      -- Block scalar headers '|' and '>' are NEVER implicit mapping keys
      else if c == 0x7C || c == 0x3E then false
      -- Double-quoted single-line key
      else if c == 0x22 then
        case skipDoubleQuotedSameLine st1 of
          Nothing -> false
          Just stAfter -> isBlockValueIndicator (skipInlineSpaces stAfter)
      -- Single-quoted single-line key
      else if c == 0x27 then
        case skipSingleQuotedSameLine st1 of
          Nothing -> false
          Just stAfter -> isBlockValueIndicator (skipInlineSpaces stAfter)
      -- Single-line flow collection key (`[a, b]: val` or `{a: 1}: val`)
      else if c == 0x5B || c == 0x7B then
        case skipFlowSameLine st1 of
          Nothing -> false
          Just stAfter -> isBlockValueIndicator (skipInlineSpaces stAfter)
      -- Alias key (`*a: val`)
      else if c == 0x2A then
        let
          stAfterStar = advance st1
          endIdx = scanAnchorName stAfterStar
          stAfter = advanceBy (endIdx - stAfterStar.pos) stAfterStar
        in
          endIdx > stAfterStar.pos && isBlockValueIndicator (skipInlineSpaces stAfter)
      -- Plain scalar key: scan on same line for ':' followed by sep before ' #' or '\n'
      else
        hasPlainColonOnLine st1

skipPropsOnSameLine :: ParserState -> ParserState
skipPropsOnSameLine st0 = tailRec go st0
  where
  go st =
    let c = peek st
    in
      if c == 0x26 then
        let
          st1 = advance st
          endIdx = scanAnchorName st1
        in
          if endIdx == st1.pos then Done st
          else Loop (skipInlineSpaces (advanceBy (endIdx - st1.pos) st1))
      else if c == 0x21 then
        let
          st1 = advance st
          endIdx =
            if peek st1 == 0x3C then
              let gt = scanUntilChar (advance st1) 0x3E
              in if gt < st1.len then gt + 1 else st1.pos
            else
              scanTagChars st1
        in
          Loop (skipInlineSpaces (advanceBy (endIdx - st1.pos) st1))
      else
        Done st

skipDoubleQuotedSameLine :: ParserState -> Maybe ParserState
skipDoubleQuotedSameLine st0 = tailRec go (st0.pos + 1)
  where
  go i
    | i >= st0.len = Done Nothing
    | otherwise =
        let c = cpCodeAt st0.cps i
        in
          if c == 0x0A then Done Nothing
          else if c == 0x5C then
            if i + 1 >= st0.len || cpCodeAt st0.cps (i + 1) == 0x0A then Done Nothing
            else Loop (i + 2)
          else if c == 0x22 then Done (Just (advanceBy (i + 1 - st0.pos) st0))
          else Loop (i + 1)

skipSingleQuotedSameLine :: ParserState -> Maybe ParserState
skipSingleQuotedSameLine st0 = tailRec go (st0.pos + 1)
  where
  go i
    | i >= st0.len = Done Nothing
    | otherwise =
        let c = cpCodeAt st0.cps i
        in
          if c == 0x0A then Done Nothing
          else if c == 0x27 then
            if i + 1 < st0.len && cpCodeAt st0.cps (i + 1) == 0x27 then Loop (i + 2)
            else Done (Just (advanceBy (i + 1 - st0.pos) st0))
          else Loop (i + 1)

skipFlowSameLine :: ParserState -> Maybe ParserState
skipFlowSameLine st0 = tailRec go { i: st0.pos, depth: 0 }
  where
  go { i, depth }
    | i >= st0.len = Done Nothing
    | otherwise =
        let c = cpCodeAt st0.cps i
        in
          if c == 0x0A then Done Nothing
          else if c == 0x22 then
            case skipDoubleQuotedSameLine (advanceBy (i - st0.pos) st0) of
              Nothing -> Done Nothing
              Just stA -> Loop { i: stA.pos, depth }
          else if c == 0x27 then
            case skipSingleQuotedSameLine (advanceBy (i - st0.pos) st0) of
              Nothing -> Done Nothing
              Just stA -> Loop { i: stA.pos, depth }
          else if c == 0x5B || c == 0x7B then
            Loop { i: i + 1, depth: depth + 1 }
          else if c == 0x5D || c == 0x7D then
            let d' = depth - 1
            in if d' == 0 then Done (Just (advanceBy (i + 1 - st0.pos) st0))
               else if d' < 0 then Done Nothing
               else Loop { i: i + 1, depth: d' }
          else
            Loop { i: i + 1, depth }

hasPlainColonOnLine :: ParserState -> Boolean
hasPlainColonOnLine st0 = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done false
    | otherwise =
        let c = cpCodeAt st0.cps i
        in
          if c == 0x0A then Done false
          else if c == 0x23 && i > st0.pos && isSpaceOrTab (cpCodeAt st0.cps (i - 1)) then Done false
          else if c == 0x3A && isPlainColonSep st0.cps st0.len i then Done true
          else Loop (i + 1)

scanPlainKeyEnd :: ParserState -> Int
scanPlainKeyEnd st0 = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done i
    | otherwise =
        let c = cpCodeAt st0.cps i
        in
          if c == 0x0A then Done i
          else if c == 0x3A && isPlainColonSep st0.cps st0.len i then Done i
          else Loop (i + 1)

-- ---------------------------------------------------------------------------
-- Low-level Cursor & Classification Helpers
-- ---------------------------------------------------------------------------

enterDepth :: ParserState -> Either YamlError ParserState
enterDepth st =
  if st.depth >= st.opts.maxDepth then
    Left (errAt st ("Maximum nesting depth (" <> show st.opts.maxDepth <> ") exceeded"))
  else
    Right (st { depth = st.depth + 1 })

exitDepth :: ParserState -> ParserState
exitDepth st = st { depth = st.depth - 1 }

currentPos :: ParserState -> SourcePos
currentPos st = { line: st.line, column: st.col }

errAt :: ParserState -> String -> YamlError
errAt st msg = YamlError { pos: currentPos st, message: msg }

isEof :: ParserState -> Boolean
isEof st = st.pos >= st.len

peek :: ParserState -> Int
peek st = cpCodeAt st.cps st.pos

peekAt :: ParserState -> Int -> Int
peekAt st off = cpCodeAt st.cps (st.pos + off)

advance :: ParserState -> ParserState
advance st
  | st.pos >= st.len = st
  | cpCodeAt st.cps st.pos == 0x0A = st { pos = st.pos + 1, line = st.line + 1, col = 1 }
  | otherwise = st { pos = st.pos + 1, col = st.col + 1 }

advanceBy :: Int -> ParserState -> ParserState
advanceBy n st
  | n <= 0 = st
  | otherwise = st { pos = st.pos + n, col = st.col + n }

isSpaceOrTab :: Int -> Boolean
isSpaceOrTab c = c == 0x20 || c == 0x09

isWhitespaceOrEof :: Int -> Boolean
isWhitespaceOrEof c = c == -1 || c == 0x0A || c == 0x20 || c == 0x09

isFlowIndicator :: Int -> Boolean
isFlowIndicator c = c == 0x2C || c == 0x5B || c == 0x5D || c == 0x7B || c == 0x7D

isPlainColonSep :: Array CP.CodePoint -> Int -> Int -> Boolean
isPlainColonSep cps len colonIdx =
  let next = if colonIdx + 1 < len then cpCodeAt cps (colonIdx + 1) else -1
  in isWhitespaceOrEof next

isFlowColonSep :: Array CP.CodePoint -> Int -> Int -> Boolean
isFlowColonSep cps len colonIdx =
  let next = if colonIdx + 1 < len then cpCodeAt cps (colonIdx + 1) else -1
  in isWhitespaceOrEof next || isFlowIndicator next

isFlowColonIndicator :: Boolean -> ParserState -> Boolean
isFlowColonIndicator allowAdjacent st =
  peek st == 0x3A && (allowAdjacent || isFlowColonSep st.cps st.len st.pos)

isBlockSeqIndicator :: ParserState -> Boolean
isBlockSeqIndicator st =
  peek st == 0x2D && isWhitespaceOrEof (peekAt st 1)

isExplicitKeyIndicator :: ParserState -> Boolean
isExplicitKeyIndicator st =
  peek st == 0x3F && isWhitespaceOrEof (peekAt st 1)

isFlowExplicitKeyIndicator :: ParserState -> Boolean
isFlowExplicitKeyIndicator st =
  peek st == 0x3F && (isWhitespaceOrEof (peekAt st 1) || isFlowIndicator (peekAt st 1))

isBlockValueIndicator :: ParserState -> Boolean
isBlockValueIndicator st =
  peek st == 0x3A && isWhitespaceOrEof (peekAt st 1)

isDocStartMarker :: ParserState -> Boolean
isDocStartMarker st =
  st.col == 1
    && peek st == 0x2D
    && peekAt st 1 == 0x2D
    && peekAt st 2 == 0x2D
    && isWhitespaceOrEof (peekAt st 3)

isDocEndMarker :: ParserState -> Boolean
isDocEndMarker st =
  st.col == 1
    && peek st == 0x2E
    && peekAt st 1 == 0x2E
    && peekAt st 2 == 0x2E
    && isWhitespaceOrEof (peekAt st 3)

skipInlineSpaces :: ParserState -> ParserState
skipInlineSpaces st0 = tailRec go st0.pos
  where
  go i
    | i < st0.len && isSpaceOrTab (cpCodeAt st0.cps i) = Loop (i + 1)
    | otherwise = Done (advanceBy (i - st0.pos) st0)

skipCommentToNewline :: ParserState -> ParserState
skipCommentToNewline st0 =
  let endIdx = scanToNewline st0.cps st0.len st0.pos
  in advanceBy (endIdx - st0.pos) st0

skipToEndOfLine :: ParserState -> ParserState
skipToEndOfLine st0 =
  let
    st1 = skipInlineSpaces st0
  in
    if peek st1 == 0x23 then skipCommentToNewline st1 else st1

skipToAfterNewline :: ParserState -> ParserState
skipToAfterNewline st0 =
  let
    st1 = skipCommentToNewline st0
  in
    if peek st1 == 0x0A then advance st1 else st1

consumeOptNewline :: ParserState -> ParserState
consumeOptNewline st = if peek st == 0x0A then advance st else st

-- | Skip blank lines and `# comment` lines in block context.
-- | Stops at the first non-space character on a content line (including a leading tab before content).
skipBlankAndCommentLines :: ParserState -> ParserState
skipBlankAndCommentLines st0 = tailRec go st0
  where
  go st =
    if isEof st then Done st
    else
      let
        spEnd = scanSpaces st.cps st.len st.pos
        st1 = advanceBy (spEnd - st.pos) st
        c = peek st1
      in
        if c == -1 then Done st1
        else if c == 0x0A then Loop (advance st1)
        else if c == 0x23 then Loop (skipToAfterNewline st1)
        else if c == 0x09 then
          let
            stWs = skipInlineSpaces st1
            c2 = peek stWs
          in
            if c2 == -1 then Done stWs
            else if c2 == 0x0A then Loop (advance stWs)
            else if c2 == 0x23 then Loop (skipToAfterNewline stWs)
            else Done st1
        else
          Done st1

scanSpaces :: Array CP.CodePoint -> Int -> Int -> Int
scanSpaces cps len start = tailRec go start
  where
  go i
    | i < len && cpCodeAt cps i == 0x20 = Loop (i + 1)
    | otherwise = Done i

scanToNewline :: Array CP.CodePoint -> Int -> Int -> Int
scanToNewline cps len start = tailRec go start
  where
  go i
    | i < len && cpCodeAt cps i /= 0x0A = Loop (i + 1)
    | otherwise = Done i

scanNonSpace :: ParserState -> Int
scanNonSpace st0 = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done i
    | isWhitespaceOrEof (cpCodeAt st0.cps i) = Done i
    | otherwise = Loop (i + 1)

scanAnchorName :: ParserState -> Int
scanAnchorName st0 = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done i
    | otherwise =
        let c = cpCodeAt st0.cps i
        in if isWhitespaceOrEof c || isFlowIndicator c then Done i else Loop (i + 1)

scanTagChars :: ParserState -> Int
scanTagChars st0 = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done i
    | otherwise =
        let c = cpCodeAt st0.cps i
        in if isWhitespaceOrEof c || isFlowIndicator c then Done i else Loop (i + 1)

scanUntilChar :: ParserState -> Int -> Int
scanUntilChar st0 target = tailRec go st0.pos
  where
  go i
    | i >= st0.len = Done i
    | otherwise =
        let c = cpCodeAt st0.cps i
        in if c == target || c == 0x0A || isSpaceOrTab c then Done i else Loop (i + 1)

sliceCps :: Array CP.CodePoint -> Int -> Int -> String
sliceCps cps start end =
  if end <= start then ""
  else CP.fromCodePointArray (Array.slice start end cps)

trimRightInline :: String -> String
trimRightInline s =
  let
    len = CU.length s
  in
    if len == 0 then s
    else case CU.charAt (len - 1) s of
      Just c | c /= ' ' && c /= '\t' -> s
      _ ->
        let
          cs = CU.toCharArray s
          end = tailRec go (Array.length cs - 1)
          go i
            | i < 0 = Done 0
            | isSpaceOrTab (toCharCode (unsafePartial (Array.unsafeIndex cs i))) = Loop (i - 1)
            | otherwise = Done (i + 1)
        in
          if end == Array.length cs then s else CU.slice 0 end s

lookupAssoc :: forall a. String -> Array (Tuple String a) -> Maybe a
lookupAssoc key arr = tailRec go 0
  where
  len = Array.length arr
  go i
    | i >= len = Done Nothing
    | otherwise =
        let Tuple k v = unsafePartial (Array.unsafeIndex arr i)
        in if k == key then Done (Just v) else Loop (i + 1)

cpCodeAt :: Array CP.CodePoint -> Int -> Int
cpCodeAt cps i =
  if i >= 0 && i < Array.length cps then
    fromEnum (unsafePartial (Array.unsafeIndex cps i))
  else
    -1

cpSingle :: Int -> String
cpSingle code = case toEnum code of
  Just cp -> CP.singleton cp
  Nothing -> ""

startsCompactBlockCollection :: ParserState -> Boolean
startsCompactBlockCollection st =
  (isBlockSeqIndicator st && not (isDocStartMarker st))
    || isExplicitKeyIndicator st
    || isImplicitMapKeyLine st

findFirstTabBetween :: ParserState -> Int -> Maybe ParserState
findFirstTabBetween st0 endPos = tailRec go st0.pos
  where
  go i
    | i >= endPos || i >= st0.len = Done Nothing
    | cpCodeAt st0.cps i == 0x09 = Done (Just (advanceBy (i - st0.pos) st0))
    | otherwise = Loop (i + 1)

isDisallowedPlainStart :: Int -> Boolean
isDisallowedPlainStart c =
  c == 0x25 -- '%'
    || c == 0x40 -- '@'
    || c == 0x60 -- '`'
    || c == 0x7C -- '|'
    || c == 0x3E -- '>'
    || c == 0x2C -- ','
    || c == 0x5D -- ']'
    || c == 0x7D -- '}'

repeatStr :: Int -> String -> String
repeatStr n s
  | n <= 0 = ""
  | otherwise =
      ST.run do
        arr <- STArray.new
        ST.for 0 n \_ -> void (STArray.push s arr)
        parts <- STArray.unsafeFreeze arr
        pure (String.joinWith "" parts)
