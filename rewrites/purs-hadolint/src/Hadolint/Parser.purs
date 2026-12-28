module Hadolint.Parser
  ( RawCommand
  , ParseError
  , parseDockerfile
  , parseDockerfileWithShell
  , rawToParsedShell
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (fromCharCode, toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Hadolint.Ast
  ( AddFlags(..)
  , Arguments(..)
  , BaseImage(..)
  , CheckArgs(..)
  , CopyFlags(..)
  , Dockerfile
  , Healthcheck(..)
  , Instruction(..)
  , InstructionPos
  , LineNumber
  , PortSpec(..)
  , Pragma(..)
  , RunFlags(..)
  , RunMount(..)
  , defaultAddFlags
  , defaultCopyFlags
  , defaultRunFlags
  , parseImageRef
  )
import Hadolint.Shell (ParsedShell, parseExecShell, parseShell)
import Partial.Unsafe (unsafePartial)

type RawCommand =
  { text :: String
  , exec :: Maybe (Array String)
  }

type ParseError =
  { line :: LineNumber
  , message :: String
  }

rawToParsedShell :: RawCommand -> ParsedShell
rawToParsedShell rc = case rc.exec of
  Just xs -> parseExecShell xs
  Nothing -> parseShell rc.text

parseDockerfileWithShell :: String -> Either ParseError (Dockerfile ParsedShell)
parseDockerfileWithShell src =
  map (map (\pos -> pos { instruction = map rawToParsedShell pos.instruction })) (parseDockerfile src)

parseDockerfile :: String -> Either ParseError (Dockerfile RawCommand)
parseDockerfile rawSrc =
  let
    normalized = normalizeNewlines rawSrc
    linesArr = String.split (String.Pattern "\n") normalized
    totalLines = Array.length linesArr
  in
    parseLines linesArr totalLines 0 '\\' true []

normalizeNewlines :: String -> String
normalizeNewlines s =
  if String.contains (String.Pattern "\r") s then
    String.replaceAll (String.Pattern "\r\n") (String.Replacement "\n")
      (String.replaceAll (String.Pattern "\r") (String.Replacement "\n") s)
  else
    s

parseLines
  :: Array String
  -> Int
  -> Int
  -> Char
  -> Boolean
  -> Array (InstructionPos RawCommand)
  -> Either ParseError (Dockerfile RawCommand)
parseLines linesArr totalLines startIdx initEsc initAllowDirectives initAcc =
  ST.run do
    out <- STArray.new
    ST.for 0 (Array.length initAcc) \k ->
      void (STArray.push (unsafePartial (Array.unsafeIndex initAcc k)) out)
    idxRef <- STRef.new startIdx
    escRef <- STRef.new initEsc
    allowDirRef <- STRef.new initAllowDirectives
    errRef <- STRef.new (Nothing :: Maybe ParseError)
    ST.while
      ( do
          i <- STRef.read idxRef
          e <- STRef.read errRef
          pure (i < totalLines && e == Nothing)
      )
      do
        i <- STRef.read idxRef
        esc <- STRef.read escRef
        allowDir <- STRef.read allowDirRef
        let rawLine = unsafePartial (Array.unsafeIndex linesArr i)
        let trimmed = trimLeft rawLine
        let lineNo = i + 1
        if CU.length trimmed == 0 then do
          void (STRef.write false allowDirRef)
          void (STRef.write (i + 1) idxRef)
        else if startsWith "#" trimmed then do
          let body = CU.drop 1 trimmed
          if allowDir then
            case parseDirective body of
              Just (Escape ch) -> do
                void (STRef.write ch escRef)
                _ <- STArray.push { instruction: Pragma (Escape ch), lineNumber: lineNo } out
                void (STRef.write (i + 1) idxRef)
              Just (Syntax syn) -> do
                _ <- STArray.push { instruction: Pragma (Syntax syn), lineNumber: lineNo } out
                void (STRef.write (i + 1) idxRef)
              Nothing -> do
                void (STRef.write false allowDirRef)
                _ <- STArray.push { instruction: Comment body, lineNumber: lineNo } out
                void (STRef.write (i + 1) idxRef)
          else do
            _ <- STArray.push { instruction: Comment body, lineNumber: lineNo } out
            void (STRef.write (i + 1) idxRef)
        else do
          void (STRef.write false allowDirRef)
          let logical = gatherLogicalLine linesArr totalLines i esc
          case parseInstructionWithHeredoc lineNo logical.text linesArr totalLines logical.nextIdx of
            Left err ->
              void (STRef.write (Just err) errRef)
            Right res -> do
              _ <- STArray.push { instruction: res.instruction, lineNumber: lineNo } out
              void (STRef.write res.nextIdx idxRef)
    mErr <- STRef.read errRef
    case mErr of
      Just e -> pure (Left e)
      Nothing -> do
        arr <- STArray.unsafeFreeze out
        pure (Right arr)

parseDirective :: String -> Maybe Pragma
parseDirective body =
  let
    s = trimSpaces body
  in
    case String.indexOf (String.Pattern "=") s of
      Nothing -> Nothing
      Just idx ->
        let
          k = String.toLower (trimSpaces (CU.take idx s))
          v = trimSpaces (CU.drop (idx + 1) s)
        in
          if k == "escape" && CU.length v == 1 then
            case CU.charAt 0 v of
              Just ch | ch == '\\' || ch == '`' -> Just (Escape ch)
              _ -> Nothing
          else if k == "syntax" && CU.length v > 0 then
            Just (Syntax v)
          else
            Nothing

-- | Gather a logical Dockerfile instruction line across escape continuations,
-- | skipping full-line comments interleaved inside a continuation.
gatherLogicalLine :: Array String -> Int -> Int -> Char -> { text :: String, nextIdx :: Int }
gatherLogicalLine linesArr totalLines startIdx esc =
  ST.run do
    parts <- STArray.new
    iRef <- STRef.new startIdx
    doneRef <- STRef.new false
    firstRef <- STRef.new true
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          pure (i < totalLines && not d)
      )
      do
        i <- STRef.read iRef
        isFirst <- STRef.read firstRef
        let line = unsafePartial (Array.unsafeIndex linesArr i)
        if not isFirst && isCommentOrEmpty line then
          void (STRef.write (i + 1) iRef)
        else do
          void (STRef.write false firstRef)
          case stripTrailingEscape esc line of
            Just withoutEsc -> do
              _ <- STArray.push withoutEsc parts
              void (STRef.write (i + 1) iRef)
            Nothing -> do
              _ <- STArray.push line parts
              void (STRef.write (i + 1) iRef)
              void (STRef.write true doneRef)
    ps <- STArray.unsafeFreeze parts
    nextI <- STRef.read iRef
    pure { text: String.joinWith "" ps, nextIdx: nextI }
  where
  isCommentOrEmpty l =
    let t = trimLeft l
    in CU.length t == 0 || startsWith "#" t

stripTrailingEscape :: Char -> String -> Maybe String
stripTrailingEscape esc line =
  let
    rtrimmed = trimRightSpaces line
    len = CU.length rtrimmed
  in
    if len > 0 && CU.charAt (len - 1) rtrimmed == Just esc then
      Just (CU.take (len - 1) rtrimmed)
    else
      Nothing

type InstParseResult =
  { instruction :: Instruction RawCommand
  , nextIdx :: Int
  }

parseInstructionWithHeredoc
  :: LineNumber
  -> String
  -> Array String
  -> Int
  -> Int
  -> Either ParseError InstParseResult
parseInstructionWithHeredoc lineNo rawText linesArr totalLines nextIdx =
  let
    trimmed = trimLeft rawText
    kwSplit = splitFirstWord trimmed
    kw = String.toUpper kwSplit.word
    rest = trimLeft kwSplit.rest
  in
    case kw of
      "FROM" ->
        map (\i -> { instruction: i, nextIdx }) (parseFrom lineNo rest)
      "RUN" ->
        parseRun lineNo rest linesArr totalLines nextIdx
      "CMD" ->
        Right { instruction: Cmd (parseCommandArgs rest), nextIdx }
      "ENTRYPOINT" ->
        Right { instruction: Entrypoint (parseCommandArgs rest), nextIdx }
      "SHELL" ->
        Right { instruction: Shell (parseCommandArgs rest), nextIdx }
      "LABEL" ->
        Right { instruction: Label (parseKeyValuePairs rest), nextIdx }
      "ENV" ->
        Right { instruction: Env (parseKeyValuePairs rest), nextIdx }
      "EXPOSE" ->
        Right { instruction: Expose (parseExpose rest), nextIdx }
      "ADD" ->
        parseAdd lineNo rest linesArr totalLines nextIdx
      "COPY" ->
        parseCopy lineNo rest linesArr totalLines nextIdx
      "VOLUME" ->
        Right { instruction: Volume (trimSpaces rest), nextIdx }
      "USER" ->
        Right { instruction: User (trimSpaces rest), nextIdx }
      "WORKDIR" ->
        Right { instruction: Workdir (trimSpaces rest), nextIdx }
      "ARG" ->
        Right { instruction: parseArg rest, nextIdx }
      "MAINTAINER" ->
        Right { instruction: Maintainer (trimSpaces rest), nextIdx }
      "STOPSIGNAL" ->
        Right { instruction: Stopsignal (trimSpaces rest), nextIdx }
      "HEALTHCHECK" ->
        map (\i -> { instruction: i, nextIdx }) (parseHealthcheck lineNo rest)
      "ONBUILD" ->
        map (\res -> res { instruction = OnBuild res.instruction })
          (parseInstructionWithHeredoc lineNo rest linesArr totalLines nextIdx)
      _ ->
        Left { line: lineNo, message: "Unknown instruction: " <> kw }

-- | Parse FROM [--platform=...] image[:tag][@digest] [AS alias]
parseFrom :: LineNumber -> String -> Either ParseError (Instruction RawCommand)
parseFrom lineNo rest =
  let
    tokens = splitShellWordsSimple rest
    st = extractFromFlags tokens Nothing
  in
    case Array.uncons st.rest of
      Nothing -> Left { line: lineNo, message: "FROM requires an image name" }
      Just { head: imgToken, tail: afterImg } ->
        let
          ref = parseImageRef imgToken
          alias = case Array.index afterImg 0, Array.index afterImg 1 of
            Just kw, Just als | String.toUpper kw == "AS" -> Just als
            _, _ -> Nothing
        in
          Right
            ( From
                ( BaseImage
                    { image: ref.image
                    , tag: ref.tag
                    , digest: ref.digest
                    , alias
                    , platform: st.platform
                    }
                )
            )
  where
  extractFromFlags toks plat =
    case Array.uncons toks of
      Just { head: t, tail: ts }
        | startsWith "--platform=" t ->
            extractFromFlags ts (Just (CU.drop 11 t))
      _ -> { platform: plat, rest: toks }

-- | Parse RUN [--mount=...] [--network=...] [--security=...] <args | <<heredoc>
parseRun
  :: LineNumber
  -> String
  -> Array String
  -> Int
  -> Int
  -> Either ParseError InstParseResult
parseRun _ rest linesArr totalLines nextIdx =
  let
    fl = extractRunFlags rest defaultRunFlags
    body = trimLeft fl.rest
  in
    case parseHeredocHeader body of
      Just hd ->
        let
          consumed = consumeHeredoc linesArr totalLines nextIdx hd.marker hd.stripTabs
          fullScript =
            if CU.length hd.afterMarker > 0 then
              hd.afterMarker <> "\n" <> consumed.body
            else
              consumed.body
        in
          Right
            { instruction: Run (ArgumentsText { text: fullScript, exec: Nothing }) fl.flags
            , nextIdx: consumed.nextIdx
            }
      Nothing ->
        Right
          { instruction: Run (parseCommandArgs body) fl.flags
          , nextIdx
          }

extractRunFlags :: String -> RunFlags -> { flags :: RunFlags, rest :: String }
extractRunFlags s (RunFlags acc) =
  let
    t = trimLeft s
  in
    if startsWith "--" t then
      let
        sp = splitFlagToken t
        tok = sp.word
        after = sp.rest
      in
        if startsWith "--mount=" tok then
          let
            m = parseRunMount (CU.drop 8 tok)
            nextAcc = RunFlags (acc { mounts = Array.snoc acc.mounts m })
          in
            extractRunFlags after nextAcc
        else if startsWith "--network=" tok then
          let
            nextAcc = RunFlags (acc { network = Just (CU.drop 10 tok) })
          in
            extractRunFlags after nextAcc
        else if startsWith "--security=" tok then
          let
            nextAcc = RunFlags (acc { security = Just (CU.drop 11 tok) })
          in
            extractRunFlags after nextAcc
        else
          { flags: RunFlags acc, rest: t }
    else
      { flags: RunFlags acc, rest: t }

parseRunMount :: String -> RunMount
parseRunMount spec =
  let
    kvs = map splitKv (String.split (String.Pattern ",") spec)
    mType = fromMaybe "bind" (lookupKv "type" kvs)
    target = fromMaybe "" (lookupFirstKv [ "target", "dst", "destination" ] kvs)
    fromStage = lookupKv "from" kvs
    source = lookupKv "source" kvs
    mId = lookupKv "id" kvs
    sharing = lookupKv "sharing" kvs
  in
    case mType of
      "cache" -> CacheMount { target, from: fromStage, source, id: mId, sharing }
      "tmpfs" -> TmpfsMount { target }
      "secret" -> SecretMount { id: mId, target: lookupFirstKv [ "target", "dst", "destination" ] kvs }
      "ssh" -> SshMount { id: mId }
      _ -> BindMount { target, from: fromStage, source }
  where
  splitKv item =
    case String.indexOf (String.Pattern "=") item of
      Just idx -> Tuple (CU.take idx item) (CU.drop (idx + 1) item)
      Nothing -> Tuple item ""
  lookupKv k = foldl (\acc (Tuple kk vv) -> if kk == k then Just vv else acc) Nothing
  lookupFirstKv ks kvs = foldl (\acc k -> case acc of
    Just _ -> acc
    Nothing -> lookupKv k kvs) Nothing ks

type HeredocHeader =
  { marker :: String
  , stripTabs :: Boolean
  , afterMarker :: String
  }

parseHeredocHeader :: String -> Maybe HeredocHeader
parseHeredocHeader s =
  if startsWith "<<" s then
    let
      afterLt = CU.drop 2 s
      stripTabs = startsWith "-" afterLt
      afterDash = if stripTabs then CU.drop 1 afterLt else afterLt
      sp = splitFirstWord afterDash
      rawMarker = sp.word
      marker = unquoteMarker rawMarker
      afterMarker = trimSpaces sp.rest
    in
      if CU.length marker > 0 then
        Just { marker, stripTabs, afterMarker }
      else
        Nothing
  else
    Nothing

unquoteMarker :: String -> String
unquoteMarker s =
  let
    len = CU.length s
  in
    if len >= 2 then
      case CU.charAt 0 s, CU.charAt (len - 1) s of
        Just '\'', Just '\'' -> CU.slice 1 (len - 1) s
        Just '"', Just '"' -> CU.slice 1 (len - 1) s
        _, _ -> s
    else
      s

consumeHeredoc :: Array String -> Int -> Int -> String -> Boolean -> { body :: String, nextIdx :: Int }
consumeHeredoc linesArr totalLines startIdx marker stripTabs =
  ST.run do
    bodyLines <- STArray.new
    iRef <- STRef.new startIdx
    doneRef <- STRef.new false
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          pure (i < totalLines && not d)
      )
      do
        i <- STRef.read iRef
        let rawLine = unsafePartial (Array.unsafeIndex linesArr i)
        let line = if stripTabs then stripLeadingTabs rawLine else rawLine
        if line == marker then do
          void (STRef.write (i + 1) iRef)
          void (STRef.write true doneRef)
        else do
          _ <- STArray.push line bodyLines
          void (STRef.write (i + 1) iRef)
    ls <- STArray.unsafeFreeze bodyLines
    nextI <- STRef.read iRef
    let body = if Array.null ls then "" else String.joinWith "\n" ls <> "\n"
    pure { body, nextIdx: nextI }
  where
  stripLeadingTabs s =
    let
      cs = CU.toCharArray s
      len = Array.length cs
      k = goTabs cs len 0
    in
      CU.drop k s
  goTabs cs len i
    | i >= len = len
    | unsafePartial (Array.unsafeIndex cs i) == '\t' = goTabs cs len (i + 1)
    | otherwise = i

parseCommandArgs :: String -> Arguments RawCommand
parseCommandArgs s =
  let
    t = trimSpaces s
  in
    case parseJsonStringArray t of
      Just arr -> ArgumentsList { text: String.joinWith " " arr, exec: Just arr }
      Nothing -> ArgumentsText { text: t, exec: Nothing }

-- | Parse COPY [--from=...] [--chown=...] [--chmod=...] [--link] [--parents] [--exclude=...] srcs... dest
parseCopy
  :: LineNumber
  -> String
  -> Array String
  -> Int
  -> Int
  -> Either ParseError InstParseResult
parseCopy lineNo rest linesArr totalLines nextIdx =
  let
    fl = extractCopyFlags rest defaultCopyFlags
    body = trimSpaces fl.rest
    args = case parseJsonStringArray body of
      Just arr -> arr
      Nothing -> splitShellWordsPreserveQuotes body
    heredocs = Array.mapMaybe parseHeredocToken args
    finalIdx = foldl (\idx hd -> (consumeHeredoc linesArr totalLines idx hd.marker hd.stripTabs).nextIdx) nextIdx heredocs
  in
    case Array.unsnoc args of
      Just { init: srcs, last: target } | Array.length srcs >= 1 ->
        Right { instruction: Copy { sources: srcs, target } fl.flags, nextIdx: finalIdx }
      _ ->
        Left { line: lineNo, message: "COPY requires at least two arguments" }

extractCopyFlags :: String -> CopyFlags -> { flags :: CopyFlags, rest :: String }
extractCopyFlags s (CopyFlags acc) =
  let
    t = trimLeft s
  in
    if startsWith "--" t then
      let
        sp = splitFlagToken t
        tok = sp.word
        after = sp.rest
      in
        if startsWith "--from=" tok then
          extractCopyFlags after (CopyFlags (acc { from = Just (CU.drop 7 tok) }))
        else if startsWith "--chown=" tok then
          extractCopyFlags after (CopyFlags (acc { chown = Just (CU.drop 8 tok) }))
        else if startsWith "--chmod=" tok then
          extractCopyFlags after (CopyFlags (acc { chmod = Just (CU.drop 8 tok) }))
        else if tok == "--link" || startsWith "--link=" tok then
          extractCopyFlags after (CopyFlags (acc { link = true }))
        else if tok == "--parents" || startsWith "--parents=" tok then
          extractCopyFlags after (CopyFlags (acc { parents = true }))
        else if startsWith "--exclude=" tok then
          extractCopyFlags after (CopyFlags (acc { exclude = Array.snoc acc.exclude (CU.drop 10 tok) }))
        else
          { flags: CopyFlags acc, rest: t }
    else
      { flags: CopyFlags acc, rest: t }

-- | Parse ADD [--chown=...] [--chmod=...] [--link] [--keep-git-dir=...] [--checksum=...] srcs... dest
parseAdd
  :: LineNumber
  -> String
  -> Array String
  -> Int
  -> Int
  -> Either ParseError InstParseResult
parseAdd lineNo rest linesArr totalLines nextIdx =
  let
    fl = extractAddFlags rest defaultAddFlags
    body = trimSpaces fl.rest
    args = case parseJsonStringArray body of
      Just arr -> arr
      Nothing -> splitShellWordsPreserveQuotes body
    heredocs = Array.mapMaybe parseHeredocToken args
    finalIdx = foldl (\idx hd -> (consumeHeredoc linesArr totalLines idx hd.marker hd.stripTabs).nextIdx) nextIdx heredocs
  in
    case Array.unsnoc args of
      Just { init: srcs, last: target } | Array.length srcs >= 1 ->
        Right { instruction: Add { sources: srcs, target } fl.flags, nextIdx: finalIdx }
      _ ->
        Left { line: lineNo, message: "ADD requires at least two arguments" }

extractAddFlags :: String -> AddFlags -> { flags :: AddFlags, rest :: String }
extractAddFlags s (AddFlags acc) =
  let
    t = trimLeft s
  in
    if startsWith "--" t then
      let
        sp = splitFlagToken t
        tok = sp.word
        after = sp.rest
      in
        if startsWith "--chown=" tok then
          extractAddFlags after (AddFlags (acc { chown = Just (CU.drop 8 tok) }))
        else if startsWith "--chmod=" tok then
          extractAddFlags after (AddFlags (acc { chmod = Just (CU.drop 8 tok) }))
        else if tok == "--link" || startsWith "--link=" tok then
          extractAddFlags after (AddFlags (acc { link = true }))
        else if startsWith "--keep-git-dir=" tok || tok == "--keep-git-dir" then
          extractAddFlags after (AddFlags (acc { keepGitDir = true }))
        else if startsWith "--checksum=" tok then
          extractAddFlags after (AddFlags (acc { checksum = Just (CU.drop 11 tok) }))
        else
          { flags: AddFlags acc, rest: t }
    else
      { flags: AddFlags acc, rest: t }

parseHeredocToken :: String -> Maybe { marker :: String, stripTabs :: Boolean }
parseHeredocToken tok =
  if startsWith "<<" tok then
    let
      afterLt = CU.drop 2 tok
      stripTabs = startsWith "-" afterLt
      marker = unquoteMarker (if stripTabs then CU.drop 1 afterLt else afterLt)
    in
      if CU.length marker > 0 then Just { marker, stripTabs } else Nothing
  else
    Nothing

-- | Parse HEALTHCHECK NONE or HEALTHCHECK [flags...] CMD <args>
parseHealthcheck :: LineNumber -> String -> Either ParseError (Instruction RawCommand)
parseHealthcheck lineNo rest =
  let
    t = trimSpaces rest
  in
    if String.toUpper t == "NONE" then
      Right (Healthcheck NoCheck)
    else
      let
        fl = extractHealthFlags t { interval: Nothing, timeout: Nothing, startPeriod: Nothing, startInterval: Nothing, retries: Nothing }
        sp = splitFirstWord (trimLeft fl.rest)
      in
        if String.toUpper sp.word == "CMD" then
          Right
            ( Healthcheck
                ( Check
                    ( CheckArgs
                        { checkCommand: parseCommandArgs (trimLeft sp.rest)
                        , interval: fl.interval
                        , timeout: fl.timeout
                        , startPeriod: fl.startPeriod
                        , startInterval: fl.startInterval
                        , retries: fl.retries
                        }
                    )
                )
            )
        else
          Left { line: lineNo, message: "HEALTHCHECK requires NONE or CMD" }
  where
  extractHealthFlags s acc =
    let
      tr = trimLeft s
    in
      if startsWith "--" tr then
        let
          sp = splitFlagToken tr
          tok = sp.word
          after = sp.rest
        in
          if startsWith "--interval=" tok then
            extractHealthFlags after (acc { interval = Just (CU.drop 11 tok) })
          else if startsWith "--timeout=" tok then
            extractHealthFlags after (acc { timeout = Just (CU.drop 10 tok) })
          else if startsWith "--start-period=" tok then
            extractHealthFlags after (acc { startPeriod = Just (CU.drop 15 tok) })
          else if startsWith "--start-interval=" tok then
            extractHealthFlags after (acc { startInterval = Just (CU.drop 17 tok) })
          else if startsWith "--retries=" tok then
            extractHealthFlags after (acc { retries = Int.fromString (CU.drop 10 tok) })
          else
            { interval: acc.interval, timeout: acc.timeout, startPeriod: acc.startPeriod, startInterval: acc.startInterval, retries: acc.retries, rest: tr }
      else
        { interval: acc.interval, timeout: acc.timeout, startPeriod: acc.startPeriod, startInterval: acc.startInterval, retries: acc.retries, rest: tr }

-- | Parse ARG NAME[=default]
parseArg :: String -> Instruction RawCommand
parseArg rest =
  let
    t = trimSpaces rest
  in
    case String.indexOf (String.Pattern "=") t of
      Just idx -> Arg (CU.take idx t) (Just (stripOuterQuotes (CU.drop (idx + 1) t)))
      Nothing -> Arg t Nothing

-- | Parse EXPOSE port specs (80, 443/tcp, 8000-8010/udp, $PORT).
parseExpose :: String -> Array PortSpec
parseExpose rest =
  Array.mapMaybe parseOnePort (splitShellWordsSimple rest)
  where
  parseOnePort tok =
    let
      clean = stripOuterQuotes tok
    in
      if String.contains (String.Pattern "$") clean then
        Just (PortVar clean)
      else
        let
          protoSplit = case String.indexOf (String.Pattern "/") clean of
            Just idx -> { portPart: CU.take idx clean, proto: Just (CU.drop (idx + 1) clean) }
            Nothing -> { portPart: clean, proto: Nothing }
        in
          case String.indexOf (String.Pattern "-") protoSplit.portPart of
            Just dashIdx ->
              case Int.fromString (CU.take dashIdx protoSplit.portPart), Int.fromString (CU.drop (dashIdx + 1) protoSplit.portPart) of
                Just lo, Just hi -> Just (PortRange lo hi protoSplit.proto)
                _, _ -> Nothing
            Nothing ->
              case Int.fromString protoSplit.portPart of
                Just p -> Just (PortSingle p protoSplit.proto)
                Nothing -> Nothing

-- | Parse ENV or LABEL key-value pairs (both `K1=V1 K2=V2` and legacy `K V` forms).
parseKeyValuePairs :: String -> Array (Tuple String String)
parseKeyValuePairs rest =
  let
    t = trimSpaces rest
  in
    if CU.length t == 0 then []
    else if isKeyEqValForm t then
      parseEqPairs t
    else
      let
        sp = splitFirstWord t
      in
        [ Tuple (stripOuterQuotes sp.word) (trimSpaces sp.rest) ]

isKeyEqValForm :: String -> Boolean
isKeyEqValForm s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    go cs len 0 false false
  where
  go cs len i inSingle inDouble
    | i >= len = false
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex cs i)
        in if inSingle then
             go cs len (i + 1) (c /= '\'') false
           else if inDouble then
             if c == '\\' && i + 1 < len then go cs len (i + 2) false true
             else go cs len (i + 1) false (c /= '"')
           else if c == '\'' then go cs len (i + 1) true false
           else if c == '"' then go cs len (i + 1) false true
           else if c == '=' then true
           else if c == ' ' || c == '\t' then false
           else go cs len (i + 1) false false

parseEqPairs :: String -> Array (Tuple String String)
parseEqPairs s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      ST.while (map (_ < len) (STRef.read iRef)) do
        i <- STRef.read iRef
        let i1 = skipSpacesIdx cs len i
        if i1 >= len then
          void (STRef.write len iRef)
        else do
          let keyRes = scanKeyToken cs len i1
          let i2 = keyRes.nextIdx
          if i2 < len && unsafePartial (Array.unsafeIndex cs i2) == '=' then do
            let valRes = scanValueToken cs len (i2 + 1)
            _ <- STArray.push (Tuple keyRes.text valRes.text) out
            void (STRef.write valRes.nextIdx iRef)
          else do
            _ <- STArray.push (Tuple keyRes.text "") out
            void (STRef.write i2 iRef)
      STArray.unsafeFreeze out

scanKeyToken :: Array Char -> Int -> Int -> { text :: String, nextIdx :: Int }
scanKeyToken cs len start =
  ST.run do
    buf <- STArray.new
    iRef <- STRef.new start
    doneRef <- STRef.new false
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          pure (i < len && not d)
      )
      do
        i <- STRef.read iRef
        let c = unsafePartial (Array.unsafeIndex cs i)
        if c == '=' || c == ' ' || c == '\t' then
          void (STRef.write true doneRef)
        else if c == '"' then do
          endI <- scanQuotedInto cs len (i + 1) '"' true buf
          void (STRef.write endI iRef)
        else if c == '\'' then do
          endI <- scanQuotedInto cs len (i + 1) '\'' false buf
          void (STRef.write endI iRef)
        else do
          _ <- STArray.push (CU.singleton c) buf
          void (STRef.write (i + 1) iRef)
    ps <- STArray.unsafeFreeze buf
    nextI <- STRef.read iRef
    pure { text: String.joinWith "" ps, nextIdx: nextI }

scanValueToken :: Array Char -> Int -> Int -> { text :: String, nextIdx :: Int }
scanValueToken cs len start =
  ST.run do
    buf <- STArray.new
    iRef <- STRef.new start
    doneRef <- STRef.new false
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          pure (i < len && not d)
      )
      do
        i <- STRef.read iRef
        let c = unsafePartial (Array.unsafeIndex cs i)
        if c == ' ' || c == '\t' then
          void (STRef.write true doneRef)
        else if c == '"' then do
          endI <- scanQuotedInto cs len (i + 1) '"' true buf
          void (STRef.write endI iRef)
        else if c == '\'' then do
          endI <- scanQuotedInto cs len (i + 1) '\'' false buf
          void (STRef.write endI iRef)
        else if c == '\\' && i + 1 < len then do
          let nc = unsafePartial (Array.unsafeIndex cs (i + 1))
          -- Preserve \$ so DL3044 sees escaped dollar signs accurately
          if nc == '$' then do
            _ <- STArray.push "\\$" buf
            void (STRef.write (i + 2) iRef)
          else if nc == ' ' || nc == '\t' then do
            _ <- STArray.push (CU.singleton nc) buf
            void (STRef.write (i + 2) iRef)
          else do
            _ <- STArray.push ("\\" <> CU.singleton nc) buf
            void (STRef.write (i + 2) iRef)
        else do
          _ <- STArray.push (CU.singleton c) buf
          void (STRef.write (i + 1) iRef)
    ps <- STArray.unsafeFreeze buf
    nextI <- STRef.read iRef
    pure { text: String.joinWith "" ps, nextIdx: nextI }

scanQuotedInto :: forall r. Array Char -> Int -> Int -> Char -> Boolean -> STArray.STArray r String -> ST.ST r Int
scanQuotedInto cs len start quote allowEsc buf = do
  iRef <- STRef.new start
  doneRef <- STRef.new false
  ST.while
    ( do
        i <- STRef.read iRef
        d <- STRef.read doneRef
        pure (i < len && not d)
    )
    do
      i <- STRef.read iRef
      let c = unsafePartial (Array.unsafeIndex cs i)
      if c == quote then do
        _ <- STRef.write (i + 1) iRef
        void (STRef.write true doneRef)
      else if allowEsc && c == '\\' && i + 1 < len then do
        let nc = unsafePartial (Array.unsafeIndex cs (i + 1))
        if nc == quote then do
          _ <- STArray.push (CU.singleton nc) buf
          void (STRef.write (i + 2) iRef)
        else if nc == '$' then do
          _ <- STArray.push "\\$" buf
          void (STRef.write (i + 2) iRef)
        else do
          _ <- STArray.push ("\\" <> CU.singleton nc) buf
          void (STRef.write (i + 2) iRef)
      else do
        _ <- STArray.push (CU.singleton c) buf
        void (STRef.write (i + 1) iRef)
  STRef.read iRef

-- | Parse a strict JSON string array `["a", "b", ...]`, returning Nothing if not valid JSON array of strings.
parseJsonStringArray :: String -> Maybe (Array String)
parseJsonStringArray s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    if len < 2 || unsafePartial (Array.unsafeIndex cs 0) /= '[' then Nothing
    else
      let
        i0 = skipJsonWs cs len 1
      in
        if i0 < len && unsafePartial (Array.unsafeIndex cs i0) == ']' then
          if skipJsonWs cs len (i0 + 1) == len then Just [] else Nothing
        else
          parseItems cs len i0 []
  where
  parseItems cs len i acc =
    let
      i1 = skipJsonWs cs len i
    in
      case parseJsonString cs len i1 of
        Nothing -> Nothing
        Just { str, nextIdx } ->
          let
            acc' = Array.snoc acc str
            i2 = skipJsonWs cs len nextIdx
          in
            if i2 >= len then Nothing
            else
              let c = unsafePartial (Array.unsafeIndex cs i2)
              in if c == ',' then parseItems cs len (i2 + 1) acc'
                 else if c == ']' then
                   if skipJsonWs cs len (i2 + 1) == len then Just acc' else Nothing
                 else Nothing

parseJsonString :: Array Char -> Int -> Int -> Maybe { str :: String, nextIdx :: Int }
parseJsonString cs len start
  | start >= len || unsafePartial (Array.unsafeIndex cs start) /= '"' = Nothing
  | otherwise =
      ST.run do
        buf <- STArray.new
        iRef <- STRef.new (start + 1)
        doneRef <- STRef.new false
        okRef <- STRef.new false
        ST.while
          ( do
              i <- STRef.read iRef
              d <- STRef.read doneRef
              pure (i < len && not d)
          )
          do
            i <- STRef.read iRef
            let c = unsafePartial (Array.unsafeIndex cs i)
            if c == '"' then do
              _ <- STRef.write (i + 1) iRef
              _ <- STRef.write true okRef
              void (STRef.write true doneRef)
            else if c == '\\' && i + 1 < len then do
              let nc = unsafePartial (Array.unsafeIndex cs (i + 1))
              case nc of
                '"' -> do
                  _ <- STArray.push "\"" buf
                  void (STRef.write (i + 2) iRef)
                '\\' -> do
                  _ <- STArray.push "\\" buf
                  void (STRef.write (i + 2) iRef)
                '/' -> do
                  _ <- STArray.push "/" buf
                  void (STRef.write (i + 2) iRef)
                'n' -> do
                  _ <- STArray.push "\n" buf
                  void (STRef.write (i + 2) iRef)
                'r' -> do
                  _ <- STArray.push "\r" buf
                  void (STRef.write (i + 2) iRef)
                't' -> do
                  _ <- STArray.push "\t" buf
                  void (STRef.write (i + 2) iRef)
                'b' -> do
                  _ <- STArray.push "\x08" buf
                  void (STRef.write (i + 2) iRef)
                'f' -> do
                  _ <- STArray.push "\x0C" buf
                  void (STRef.write (i + 2) iRef)
                'u' | i + 5 < len -> do
                  let cp = parseHex4 cs (i + 2)
                  case fromCharCode cp of
                    Just ch -> do
                      _ <- STArray.push (CU.singleton ch) buf
                      void (STRef.write (i + 6) iRef)
                    Nothing ->
                      void (STRef.write true doneRef)
                _ ->
                  void (STRef.write true doneRef)
            else do
              _ <- STArray.push (CU.singleton c) buf
              void (STRef.write (i + 1) iRef)
        ok <- STRef.read okRef
        if ok then do
          ps <- STArray.unsafeFreeze buf
          nextI <- STRef.read iRef
          pure (Just { str: String.joinWith "" ps, nextIdx: nextI })
        else
          pure Nothing

parseHex4 :: Array Char -> Int -> Int
parseHex4 cs idx =
  hexVal (unsafePartial (Array.unsafeIndex cs idx)) * 4096
    + hexVal (unsafePartial (Array.unsafeIndex cs (idx + 1))) * 256
    + hexVal (unsafePartial (Array.unsafeIndex cs (idx + 2))) * 16
    + hexVal (unsafePartial (Array.unsafeIndex cs (idx + 3)))
  where
  hexVal c =
    let code = toCharCode c
    in if code >= 0x30 && code <= 0x39 then code - 0x30
       else if code >= 0x41 && code <= 0x46 then code - 0x41 + 10
       else if code >= 0x61 && code <= 0x66 then code - 0x61 + 10
       else 0

skipJsonWs :: Array Char -> Int -> Int -> Int
skipJsonWs cs len i
  | i >= len = len
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex cs i)
      in if c == ' ' || c == '\t' || c == '\n' || c == '\r' then skipJsonWs cs len (i + 1) else i

splitFirstWord :: String -> { word :: String, rest :: String }
splitFirstWord s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    endI = scanEnd cs len 0
  in
    { word: CU.take endI s, rest: CU.drop endI s }
  where
  scanEnd cs len i
    | i >= len = len
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex cs i)
        in if c == ' ' || c == '\t' then i else scanEnd cs len (i + 1)

splitFlagToken :: String -> { word :: String, rest :: String }
splitFlagToken s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    endI = scan cs len 0 false false
  in
    { word: CU.take endI s, rest: CU.drop endI s }
  where
  scan cs len i inSingle inDouble
    | i >= len = len
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex cs i)
        in if inSingle then scan cs len (i + 1) (c /= '\'') false
           else if inDouble then
             if c == '\\' && i + 1 < len then scan cs len (i + 2) false true
             else scan cs len (i + 1) false (c /= '"')
           else if c == '\'' then scan cs len (i + 1) true false
           else if c == '"' then scan cs len (i + 1) false true
           else if c == ' ' || c == '\t' then i
           else scan cs len (i + 1) false false

splitShellWordsSimple :: String -> Array String
splitShellWordsSimple s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      ST.while (map (_ < len) (STRef.read iRef)) do
        i <- STRef.read iRef
        let i1 = skipSpacesIdx cs len i
        if i1 >= len then
          void (STRef.write len iRef)
        else do
          let sp = scanSimpleWord cs len i1
          _ <- STArray.push sp.word out
          void (STRef.write sp.nextIdx iRef)
      STArray.unsafeFreeze out

scanSimpleWord :: Array Char -> Int -> Int -> { word :: String, nextIdx :: Int }
scanSimpleWord cs len start =
  ST.run do
    buf <- STArray.new
    iRef <- STRef.new start
    doneRef <- STRef.new false
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          pure (i < len && not d)
      )
      do
        i <- STRef.read iRef
        let c = unsafePartial (Array.unsafeIndex cs i)
        if c == ' ' || c == '\t' then
          void (STRef.write true doneRef)
        else if c == '"' then do
          endI <- scanQuotedInto cs len (i + 1) '"' true buf
          void (STRef.write endI iRef)
        else if c == '\'' then do
          endI <- scanQuotedInto cs len (i + 1) '\'' false buf
          void (STRef.write endI iRef)
        else do
          _ <- STArray.push (CU.singleton c) buf
          void (STRef.write (i + 1) iRef)
    ps <- STArray.unsafeFreeze buf
    nextI <- STRef.read iRef
    pure { word: String.joinWith "" ps, nextIdx: nextI }

splitShellWordsPreserveQuotes :: String -> Array String
splitShellWordsPreserveQuotes s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      ST.while (map (_ < len) (STRef.read iRef)) do
        i <- STRef.read iRef
        let i1 = skipSpacesIdx cs len i
        if i1 >= len then
          void (STRef.write len iRef)
        else do
          let endI = scanPreservedEnd cs len i1 false false
          _ <- STArray.push (CU.slice i1 endI s) out
          void (STRef.write endI iRef)
      STArray.unsafeFreeze out
  where
  scanPreservedEnd cs len i inS inD
    | i >= len = len
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex cs i)
        in if inS then scanPreservedEnd cs len (i + 1) (c /= '\'') false
           else if inD then
             if c == '\\' && i + 1 < len then scanPreservedEnd cs len (i + 2) false true
             else scanPreservedEnd cs len (i + 1) false (c /= '"')
           else if c == '\'' then scanPreservedEnd cs len (i + 1) true false
           else if c == '"' then scanPreservedEnd cs len (i + 1) false true
           else if c == ' ' || c == '\t' then i
           else scanPreservedEnd cs len (i + 1) false false

skipSpacesIdx :: Array Char -> Int -> Int -> Int
skipSpacesIdx cs len i
  | i >= len = len
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex cs i)
      in if c == ' ' || c == '\t' then skipSpacesIdx cs len (i + 1) else i

trimLeft :: String -> String
trimLeft s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    CU.drop (skipSpacesIdx cs len 0) s

trimRightSpaces :: String -> String
trimRightSpaces s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    endI = goRight cs len
  in
    CU.take endI s
  where
  goRight cs i
    | i <= 0 = 0
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex cs (i - 1))
        in if c == ' ' || c == '\t' then goRight cs (i - 1) else i

trimSpaces :: String -> String
trimSpaces s = trimRightSpaces (trimLeft s)

stripOuterQuotes :: String -> String
stripOuterQuotes s =
  let len = CU.length s
  in if len >= 2 then
       case CU.charAt 0 s, CU.charAt (len - 1) s of
         Just '"', Just '"' -> CU.slice 1 (len - 1) s
         Just '\'', Just '\'' -> CU.slice 1 (len - 1) s
         _, _ -> s
     else s

startsWith :: String -> String -> Boolean
startsWith pfx s = CU.take (CU.length pfx) s == pfx
