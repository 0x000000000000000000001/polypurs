module Hadolint.Shell
  ( CmdPart
  , Command
  , ParsedShell
  , parseShell
  , parseExecShell
  , nonPosixShells
  , heredocShells
  , heredocShell
  , pipefailShells
  , heredocSetsPipefail
  , setsPipefailBeforePipe
  , enablesPipefail
  , hasPipeline
  , shellBasename
  , hasPipes
  , allCommands
  , noCommands
  , anyCommands
  , findCommandIndex
  , findCommandNames
  , cmdHasArgs
  , cmdsHaveArgs
  , cmdHasAllArgs
  , cmdsHaveAllArgs
  , isRecursiveRemoval
  , cmdHasPrefixArg
  , getArgs
  , getAllFlags
  , getArgsNoFlags
  , hasFlag
  , countFlag
  , hasAnyFlag
  , hasArg
  , dropFlagArg
  , getFlagArg
  , usingProgram
  , isPipInstall
  , hasSubsequence
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Foldable (elem, foldl, notElem)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

type CmdPart =
  { arg :: String
  , partId :: Int
  }

type Command =
  { name :: String
  , arguments :: Array CmdPart
  , flags :: Array CmdPart
  }

type ParsedShell =
  { original :: String
  , presentCommands :: Array Command
  , hasPipe :: Boolean
  }

nonPosixShells :: Array String
nonPosixShells = [ "pwsh", "powershell", "cmd" ]

heredocShells :: Array String
heredocShells = [ "bash", "sh", "dash", "ash", "zsh", "ksh" ]

pipefailShells :: Array String
pipefailShells = [ "bash", "zsh", "ash", "ksh" ]

shellBasename :: String -> String
shellBasename s =
  case Array.last (String.split (String.Pattern "/") s) of
    Just b -> b
    Nothing -> s

heredocShell :: String -> Maybe (Tuple String String)
heredocShell txt =
  let
    ls = splitLines txt
  in
    case Array.uncons ls of
      Just { head: first, tail: rest }
        | Array.length rest > 0 ->
            let
              sh = shellBasename (String.trim first)
            in
              if elem sh heredocShells then
                Just (Tuple sh (String.joinWith "\n" rest <> "\n"))
              else
                Nothing
      _ -> Nothing

heredocSetsPipefail :: ParsedShell -> Boolean
heredocSetsPipefail ps =
  case heredocShell ps.original of
    Just (Tuple sh body) | elem sh pipefailShells -> setsPipefailBeforePipe body
    _ -> false

setsPipefailBeforePipe :: String -> Boolean
setsPipefailBeforePipe body =
  let
    ls = splitLines body
    setLine = Array.findIndex enablesPipefail ls
    pipeLine = Array.findIndex hasPipeline ls
  in
    case setLine, pipeLine of
      Just s, Just p -> s < p
      _, _ -> false

enablesPipefail :: String -> Boolean
enablesPipefail line =
  case splitWords (trimLeft line) of
    words -> case Array.uncons words of
      Just { head: "set", tail: args } -> enables args 0 (Array.length args)
      _ -> false
  where
  enables args i len
    | i >= len = false
    | otherwise =
        let
          flag = unsafePartial (Array.unsafeIndex args i)
        in
          if flag == "--" then false
          else if flag == "-o" then
            case Array.index args (i + 1) of
              Just "pipefail" -> true
              Just _ -> enables args (i + 2) len
              Nothing -> false
          else case oOption flag of
            Just optName ->
              if CU.length optName == 0 then
                case Array.index args (i + 1) of
                  Just "pipefail" -> true
                  Just _ -> enables args (i + 2) len
                  Nothing -> false
              else
                optName == "pipefail" || enables args (i + 1) len
            Nothing ->
              if startsWith "-" flag then enables args (i + 1) len
              else false

  oOption f =
    if startsWith "-" f && not (startsWith "--" f) && CU.length f > 2 then
      let
        body = CU.drop 1 f
      in
        case String.indexOf (String.Pattern "o") body of
          Just idx -> Just (CU.drop (idx + 1) body)
          Nothing -> Nothing
    else
      Nothing

data QuoteMode = QNone | QSingle | QDouble

hasPipeline :: String -> Boolean
hasPipeline line =
  let
    cs = CU.toCharArray line
    len = Array.length cs
  in
    scan cs len 0 QNone true
  where
  scan cs len i mode boundary
    | i >= len = false
    | otherwise =
        let
          c = unsafePartial (Array.unsafeIndex cs i)
        in
          case mode of
            QSingle ->
              if c == '\'' then scan cs len (i + 1) QNone false
              else scan cs len (i + 1) QSingle false
            QDouble ->
              if c == '"' then scan cs len (i + 1) QNone false
              else if c == '\\' && i + 1 < len then scan cs len (i + 2) QDouble false
              else scan cs len (i + 1) QDouble false
            QNone ->
              if c == '\'' then scan cs len (i + 1) QSingle false
              else if c == '"' then scan cs len (i + 1) QDouble false
              else if c == '\\' && i + 1 < len then scan cs len (i + 2) QNone false
              else if boundary && c == '#' then false
              else if c == '|' then
                if i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == '|' then
                  scan cs len (i + 2) QNone false
                else
                  true
              else
                scan cs len (i + 1) QNone (c == ' ' || c == '\t')

-- | Parse exec-form JSON arguments (e.g. `RUN ["apt-get", "-y", "install", "curl"]`).
parseExecShell :: Array String -> ParsedShell
parseExecShell parts =
  let
    orig = String.joinWith " " parts
  in
    case Array.uncons parts of
      Nothing -> { original: orig, presentCommands: [], hasPipe: false }
      Just { head: cmdName, tail: rawArgs } ->
        let
          cmd = mkCommand cmdName rawArgs
        in
          { original: orig, presentCommands: [ cmd ], hasPipe: false }

mkCommand :: String -> Array String -> Command
mkCommand cmdName rawArgs =
  let
    cmdParts = Array.mapWithIndex (\idx a -> { arg: a, partId: idx + 1 }) rawArgs
  in
    { name: cmdName
    , arguments: cmdParts
    , flags: getAllFlags cmdParts
    }

data ShToken
  = TokWord String
  | TokPipe
  | TokSep
  | TokRedirect
  | TokSubshellOpen
  | TokSubshellClose

-- | Pure POSIX shell command and pipeline extractor.
-- | Extracts all simple commands (including inside `&&`, `||`, `;`, `|`, subshells,
-- | control structures, and `$(...)` / backtick command substitutions), normalizing
-- | `$VAR` to `${VAR}` to match ShellCheck's AST simplification in Hadolint.
parseShell :: String -> ParsedShell
parseShell txt =
  let
    res = parseScriptTokens txt
  in
    { original: txt
    , presentCommands: res.commands
    , hasPipe: res.hasPipe
    }

parseScriptTokens :: String -> { commands :: Array Command, hasPipe :: Boolean }
parseScriptTokens txt =
  let
    cs = CU.toCharArray txt
    len = Array.length cs
  in
    ST.run do
      tokensRef <- STArray.new
      nestedCmds <- STArray.new
      hasPipeRef <- STRef.new false
      iRef <- STRef.new 0
      ST.while (map (_ < len) (STRef.read iRef)) do
        i <- STRef.read iRef
        let c = unsafePartial (Array.unsafeIndex cs i)
        if c == ' ' || c == '\t' || c == '\r' then
          void (STRef.write (i + 1) iRef)
        else if c == '\n' then do
          _ <- STArray.push TokSep tokensRef
          void (STRef.write (i + 1) iRef)
        else if c == '\\' && i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == '\n' then
          void (STRef.write (i + 2) iRef)
        else if c == '#' then do
          let nextI = skipToNewline cs len (i + 1)
          void (STRef.write nextI iRef)
        else if c == ';' then do
          _ <- STArray.push TokSep tokensRef
          let step = if i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == ';' then 2 else 1
          void (STRef.write (i + step) iRef)
        else if c == '|' then
          if i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == '|' then do
            _ <- STArray.push TokSep tokensRef
            void (STRef.write (i + 2) iRef)
          else if i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == '&' then do
            _ <- STRef.write true hasPipeRef
            _ <- STArray.push TokPipe tokensRef
            void (STRef.write (i + 2) iRef)
          else do
            _ <- STRef.write true hasPipeRef
            _ <- STArray.push TokPipe tokensRef
            void (STRef.write (i + 1) iRef)
        else if c == '&' then
          if i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == '&' then do
            _ <- STArray.push TokSep tokensRef
            void (STRef.write (i + 2) iRef)
          else if i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == '>' then do
            _ <- STArray.push TokRedirect tokensRef
            let step = if i + 2 < len && unsafePartial (Array.unsafeIndex cs (i + 2)) == '>' then 3 else 2
            void (STRef.write (i + step) iRef)
          else do
            _ <- STArray.push TokSep tokensRef
            void (STRef.write (i + 1) iRef)
        else if c == '(' then do
          _ <- STArray.push TokSubshellOpen tokensRef
          void (STRef.write (i + 1) iRef)
        else if c == ')' then do
          _ <- STArray.push TokSubshellClose tokensRef
          void (STRef.write (i + 1) iRef)
        else if c == '>' || c == '<' then do
          let nextI = scanRedirectOp cs len i
          if isInlineRedirectTarget cs i nextI then do
            -- Self-contained fd redirect like `>&1`
            void (STRef.write nextI iRef)
          else do
            _ <- STArray.push TokRedirect tokensRef
            void (STRef.write nextI iRef)
        else if isDigitChar c && i + 1 < len && (unsafePartial (Array.unsafeIndex cs (i + 1)) == '>' || unsafePartial (Array.unsafeIndex cs (i + 1)) == '<') then do
          let nextI = scanRedirectOp cs len (i + 1)
          if isInlineRedirectTarget cs (i + 1) nextI then
            void (STRef.write nextI iRef)
          else do
            _ <- STArray.push TokRedirect tokensRef
            void (STRef.write nextI iRef)
        else do
          let w = scanWord cs len i
          _ <- STArray.push (TokWord w.word) tokensRef
          when w.hasPipe (void (STRef.write true hasPipeRef))
          ST.for 0 (Array.length w.subCommands) \k ->
            void (STArray.push (unsafePartial (Array.unsafeIndex w.subCommands k)) nestedCmds)
          void (STRef.write w.nextIdx iRef)
      toks <- STArray.unsafeFreeze tokensRef
      subs <- STArray.unsafeFreeze nestedCmds
      hp <- STRef.read hasPipeRef
      let topCmds = extractCommandsFromTokens toks
      pure { commands: topCmds <> subs, hasPipe: hp }

isInlineRedirectTarget :: Array Char -> Int -> Int -> Boolean
isInlineRedirectTarget cs start end =
  end - start >= 3
    && unsafePartial (Array.unsafeIndex cs (start + 1)) == '&'
    && ( let ch = unsafePartial (Array.unsafeIndex cs (start + 2))
         in isDigitChar ch || ch == '-'
       )

scanRedirectOp :: Array Char -> Int -> Int -> Int
scanRedirectOp cs len i =
  let
    c = unsafePartial (Array.unsafeIndex cs i)
  in
    if i + 1 < len then
      let
        c2 = unsafePartial (Array.unsafeIndex cs (i + 1))
      in
        if c == '>' && c2 == '>' then i + 2
        else if c == '<' && c2 == '<' then
          if i + 2 < len && (unsafePartial (Array.unsafeIndex cs (i + 2)) == '<' || unsafePartial (Array.unsafeIndex cs (i + 2)) == '-') then i + 3
          else i + 2
        else if (c == '>' || c == '<') && c2 == '&' then
          let
            k = skipDigitsOrDash cs len (i + 2)
          in
            k
        else if c == '>' && c2 == '|' then i + 2
        else if c == '<' && c2 == '>' then i + 2
        else i + 1
    else
      i + 1

skipDigitsOrDash :: Array Char -> Int -> Int -> Int
skipDigitsOrDash cs len j
  | j >= len = len
  | otherwise =
      let ch = unsafePartial (Array.unsafeIndex cs j)
      in if isDigitChar ch || ch == '-' then skipDigitsOrDash cs len (j + 1) else j

skipToNewline :: Array Char -> Int -> Int -> Int
skipToNewline cs len i
  | i >= len = len
  | unsafePartial (Array.unsafeIndex cs i) == '\n' = i
  | otherwise = skipToNewline cs len (i + 1)

type WordScan =
  { word :: String
  , nextIdx :: Int
  , subCommands :: Array Command
  , hasPipe :: Boolean
  }

scanWord :: Array Char -> Int -> Int -> WordScan
scanWord cs len start =
  ST.run do
    buf <- STArray.new
    subCmds <- STArray.new
    hpRef <- STRef.new false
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
        if isWordBreak c then
          void (STRef.write true doneRef)
        else if c == '\\' then
          if i + 1 < len then do
            let nc = unsafePartial (Array.unsafeIndex cs (i + 1))
            if nc == '\n' then
              void (STRef.write (i + 2) iRef)
            else do
              _ <- STArray.push (CU.singleton nc) buf
              void (STRef.write (i + 2) iRef)
          else
            void (STRef.write (i + 1) iRef)
        else if c == '\'' then do
          endQ <- scanSingleQuoted cs len (i + 1) buf
          void (STRef.write endQ iRef)
        else if c == '"' then do
          dq <- scanDoubleQuoted cs len (i + 1) buf
          when dq.hasPipe (void (STRef.write true hpRef))
          ST.for 0 (Array.length dq.subCommands) \k ->
            void (STArray.push (unsafePartial (Array.unsafeIndex dq.subCommands k)) subCmds)
          void (STRef.write dq.nextIdx iRef)
        else if c == '$' then do
          dv <- scanDollar cs len (i + 1) buf
          when dv.hasPipe (void (STRef.write true hpRef))
          ST.for 0 (Array.length dv.subCommands) \k ->
            void (STArray.push (unsafePartial (Array.unsafeIndex dv.subCommands k)) subCmds)
          void (STRef.write dv.nextIdx iRef)
        else if c == '`' then do
          let bt = scanBacktick cs len (i + 1)
          _ <- STArray.push "${VAR}" buf
          when bt.hasPipe (void (STRef.write true hpRef))
          ST.for 0 (Array.length bt.subCommands) \k ->
            void (STArray.push (unsafePartial (Array.unsafeIndex bt.subCommands k)) subCmds)
          void (STRef.write bt.nextIdx iRef)
        else do
          _ <- STArray.push (CU.singleton c) buf
          void (STRef.write (i + 1) iRef)
    parts <- STArray.unsafeFreeze buf
    subs <- STArray.unsafeFreeze subCmds
    hp <- STRef.read hpRef
    nextI <- STRef.read iRef
    pure
      { word: String.joinWith "" parts
      , nextIdx: if nextI == start then start + 1 else nextI
      , subCommands: subs
      , hasPipe: hp
      }

isWordBreak :: Char -> Boolean
isWordBreak c =
  c == ' ' || c == '\t' || c == '\n' || c == '\r'
    || c == ';' || c == '|' || c == '&'
    || c == '(' || c == ')' || c == '<' || c == '>'

scanSingleQuoted :: forall r. Array Char -> Int -> Int -> STArray.STArray r String -> ST.ST r Int
scanSingleQuoted cs len start buf = do
  iRef <- STRef.new start
  ST.while
    ( do
        i <- STRef.read iRef
        pure (i < len && unsafePartial (Array.unsafeIndex cs i) /= '\'')
    )
    do
      i <- STRef.read iRef
      _ <- STArray.push (CU.singleton (unsafePartial (Array.unsafeIndex cs i))) buf
      void (STRef.write (i + 1) iRef)
  endI <- STRef.read iRef
  pure (if endI < len then endI + 1 else endI)

scanDoubleQuoted
  :: forall r
   . Array Char
  -> Int
  -> Int
  -> STArray.STArray r String
  -> ST.ST r { nextIdx :: Int, subCommands :: Array Command, hasPipe :: Boolean }
scanDoubleQuoted cs len start buf = do
  subCmds <- STArray.new
  hpRef <- STRef.new false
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
      if c == '"' then do
        _ <- STRef.write (i + 1) iRef
        void (STRef.write true doneRef)
      else if c == '\\' && i + 1 < len then do
        let nc = unsafePartial (Array.unsafeIndex cs (i + 1))
        if nc == '\n' then
          void (STRef.write (i + 2) iRef)
        else if nc == '"' || nc == '\\' || nc == '$' || nc == '`' then do
          _ <- STArray.push (CU.singleton nc) buf
          void (STRef.write (i + 2) iRef)
        else do
          _ <- STArray.push ("\\" <> CU.singleton nc) buf
          void (STRef.write (i + 2) iRef)
      else if c == '$' then do
        dv <- scanDollar cs len (i + 1) buf
        when dv.hasPipe (void (STRef.write true hpRef))
        ST.for 0 (Array.length dv.subCommands) \k ->
          void (STArray.push (unsafePartial (Array.unsafeIndex dv.subCommands k)) subCmds)
        void (STRef.write dv.nextIdx iRef)
      else if c == '`' then do
        let bt = scanBacktick cs len (i + 1)
        _ <- STArray.push "${VAR}" buf
        when bt.hasPipe (void (STRef.write true hpRef))
        ST.for 0 (Array.length bt.subCommands) \k ->
          void (STArray.push (unsafePartial (Array.unsafeIndex bt.subCommands k)) subCmds)
        void (STRef.write bt.nextIdx iRef)
      else do
        _ <- STArray.push (CU.singleton c) buf
        void (STRef.write (i + 1) iRef)
  nextI <- STRef.read iRef
  subs <- STArray.unsafeFreeze subCmds
  hp <- STRef.read hpRef
  pure { nextIdx: nextI, subCommands: subs, hasPipe: hp }

scanDollar
  :: forall r
   . Array Char
  -> Int
  -> Int
  -> STArray.STArray r String
  -> ST.ST r { nextIdx :: Int, subCommands :: Array Command, hasPipe :: Boolean }
scanDollar cs len i buf
  | i >= len = do
      _ <- STArray.push "$" buf
      pure { nextIdx: len, subCommands: [], hasPipe: false }
  | otherwise =
      let
        c = unsafePartial (Array.unsafeIndex cs i)
      in
        if c == '{' then do
          let endBrace = findMatchingBrace cs len (i + 1) 1
          let inner = CU.fromCharArray (Array.slice (i + 1) (if endBrace > i + 1 && endBrace <= len then endBrace - 1 else endBrace) cs)
          _ <- STArray.push ("${" <> inner <> "}") buf
          pure { nextIdx: endBrace, subCommands: [], hasPipe: false }
        else if c == '(' then
          if i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == '(' then do
            -- Arithmetic expansion $(( ... ))
            let endArith = findDoubleParenClose cs len (i + 2)
            _ <- STArray.push "${VAR}" buf
            pure { nextIdx: endArith, subCommands: [], hasPipe: false }
          else do
            -- Command substitution $( ... )
            let endSub = findMatchingParen cs len (i + 1) 1
            let innerEnd = if endSub > i + 1 && endSub <= len then endSub - 1 else endSub
            let innerStr = CU.fromCharArray (Array.slice (i + 1) innerEnd cs)
            let parsedInner = parseScriptTokens innerStr
            _ <- STArray.push ("${" <> innerStr <> "}") buf
            pure { nextIdx: endSub, subCommands: parsedInner.commands, hasPipe: parsedInner.hasPipe }
        else if c == '\'' then do
          -- ANSI-C quoting $'...'
          endQ <- scanAnsiSingleQuoted cs len (i + 1) buf
          pure { nextIdx: endQ, subCommands: [], hasPipe: false }
        else if isVarStart c then do
          let endVar = scanVarName cs len (i + 1)
          let varName = CU.fromCharArray (Array.slice i endVar cs)
          _ <- STArray.push ("${" <> varName <> "}") buf
          pure { nextIdx: endVar, subCommands: [], hasPipe: false }
        else do
          _ <- STArray.push "$" buf
          pure { nextIdx: i, subCommands: [], hasPipe: false }

scanAnsiSingleQuoted :: forall r. Array Char -> Int -> Int -> STArray.STArray r String -> ST.ST r Int
scanAnsiSingleQuoted cs len start buf = do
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
      if c == '\'' then do
        _ <- STRef.write (i + 1) iRef
        void (STRef.write true doneRef)
      else if c == '\\' && i + 1 < len then do
        let nc = unsafePartial (Array.unsafeIndex cs (i + 1))
        let rep = case nc of
              'n' -> "\n"
              't' -> "\t"
              'r' -> "\r"
              _ -> CU.singleton nc
        _ <- STArray.push rep buf
        void (STRef.write (i + 2) iRef)
      else do
        _ <- STArray.push (CU.singleton c) buf
        void (STRef.write (i + 1) iRef)
  STRef.read iRef

scanBacktick :: Array Char -> Int -> Int -> { nextIdx :: Int, subCommands :: Array Command, hasPipe :: Boolean }
scanBacktick cs len start =
  let
    endBt = findBacktickEnd cs len start
    innerEnd = if endBt > start && endBt <= len && unsafePartial (Array.unsafeIndex cs (endBt - 1)) == '`' then endBt - 1 else endBt
    innerStr = CU.fromCharArray (Array.slice start innerEnd cs)
    parsedInner = parseScriptTokens innerStr
  in
    { nextIdx: endBt, subCommands: parsedInner.commands, hasPipe: parsedInner.hasPipe }

findBacktickEnd :: Array Char -> Int -> Int -> Int
findBacktickEnd cs len i
  | i >= len = len
  | unsafePartial (Array.unsafeIndex cs i) == '\\' && i + 1 < len = findBacktickEnd cs len (i + 2)
  | unsafePartial (Array.unsafeIndex cs i) == '`' = i + 1
  | otherwise = findBacktickEnd cs len (i + 1)

findMatchingBrace :: Array Char -> Int -> Int -> Int -> Int
findMatchingBrace cs len i depth
  | i >= len = len
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex cs i)
      in if c == '\\' && i + 1 < len then findMatchingBrace cs len (i + 2) depth
         else if c == '{' then findMatchingBrace cs len (i + 1) (depth + 1)
         else if c == '}' then
           if depth <= 1 then i + 1 else findMatchingBrace cs len (i + 1) (depth - 1)
         else findMatchingBrace cs len (i + 1) depth

findDoubleParenClose :: Array Char -> Int -> Int -> Int
findDoubleParenClose cs len i
  | i >= len = len
  | unsafePartial (Array.unsafeIndex cs i) == ')' && i + 1 < len && unsafePartial (Array.unsafeIndex cs (i + 1)) == ')' = i + 2
  | otherwise = findDoubleParenClose cs len (i + 1)

findMatchingParen :: Array Char -> Int -> Int -> Int -> Int
findMatchingParen cs len i depth
  | i >= len = len
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex cs i)
      in if c == '\\' && i + 1 < len then findMatchingParen cs len (i + 2) depth
         else if c == '\'' then findMatchingParen cs len (skipSingleQuoteIdx cs len (i + 1)) depth
         else if c == '"' then findMatchingParen cs len (skipDoubleQuoteIdx cs len (i + 1)) depth
         else if c == '(' then findMatchingParen cs len (i + 1) (depth + 1)
         else if c == ')' then
           if depth <= 1 then i + 1 else findMatchingParen cs len (i + 1) (depth - 1)
         else findMatchingParen cs len (i + 1) depth

skipSingleQuoteIdx :: Array Char -> Int -> Int -> Int
skipSingleQuoteIdx cs len i
  | i >= len = len
  | unsafePartial (Array.unsafeIndex cs i) == '\'' = i + 1
  | otherwise = skipSingleQuoteIdx cs len (i + 1)

skipDoubleQuoteIdx :: Array Char -> Int -> Int -> Int
skipDoubleQuoteIdx cs len i
  | i >= len = len
  | unsafePartial (Array.unsafeIndex cs i) == '\\' && i + 1 < len = skipDoubleQuoteIdx cs len (i + 2)
  | unsafePartial (Array.unsafeIndex cs i) == '"' = i + 1
  | otherwise = skipDoubleQuoteIdx cs len (i + 1)

scanVarName :: Array Char -> Int -> Int -> Int
scanVarName cs len i
  | i >= len = len
  | isVarChar (unsafePartial (Array.unsafeIndex cs i)) = scanVarName cs len (i + 1)
  | otherwise = i

isVarStart :: Char -> Boolean
isVarStart c =
  let code = toCharCode c
  in c == '_' || (code >= 0x41 && code <= 0x5A) || (code >= 0x61 && code <= 0x7A)

isVarChar :: Char -> Boolean
isVarChar c = isVarStart c || isDigitChar c

isDigitChar :: Char -> Boolean
isDigitChar c =
  let code = toCharCode c
  in code >= 0x30 && code <= 0x39

isEnvAssignment :: String -> Boolean
isEnvAssignment w =
  case String.indexOf (String.Pattern "=") w of
    Just idx | idx > 0 ->
      let
        lhs = CU.take idx w
        cs = CU.toCharArray lhs
      in
        case Array.uncons cs of
          Just { head, tail } -> isVarStart head && Array.all isVarChar tail
          Nothing -> false
    _ -> false

-- | Shell control keywords that introduce or close command lists without being simple commands.
isLeadKeyword :: String -> Boolean
isLeadKeyword w =
  w == "if" || w == "then" || w == "elif" || w == "else" || w == "fi"
    || w == "do" || w == "done" || w == "while" || w == "until"
    || w == "{" || w == "}" || w == "!" || w == "time" || w == "coproc"
    || w == "esac"

extractCommandsFromTokens :: Array ShToken -> Array Command
extractCommandsFromTokens toks =
  let
    n = Array.length toks
  in
    ST.run do
      cmds <- STArray.new
      curWords <- STArray.new
      skipNextRef <- STRef.new false
      inForHeaderRef <- STRef.new false
      inCaseHeaderRef <- STRef.new false
      let
        flushCmd = do
          ws <- STArray.freeze curWords
          _ <- STArray.splice 0 (Array.length ws) [] curWords
          case Array.uncons ws of
            Just { head: cmdName, tail: rawArgs } ->
              void (STArray.push (mkCommand cmdName rawArgs) cmds)
            Nothing -> pure unit
      ST.for 0 n \i -> do
        let tok = unsafePartial (Array.unsafeIndex toks i)
        skipNext <- STRef.read skipNextRef
        if skipNext then do
          void (STRef.write false skipNextRef)
          case tok of
            TokSep -> flushCmd
            TokPipe -> flushCmd
            TokSubshellOpen -> flushCmd
            TokSubshellClose -> flushCmd
            _ -> pure unit
        else
          case tok of
            TokSep -> do
              void (STRef.write false inForHeaderRef)
              void (STRef.write false inCaseHeaderRef)
              flushCmd
            TokPipe -> do
              void (STRef.write false inForHeaderRef)
              void (STRef.write false inCaseHeaderRef)
              flushCmd
            TokSubshellOpen -> do
              flushCmd
            TokSubshellClose -> do
              flushCmd
            TokRedirect ->
              void (STRef.write true skipNextRef)
            TokWord w -> do
              inFor <- STRef.read inForHeaderRef
              inCase <- STRef.read inCaseHeaderRef
              if inFor then
                when (w == "do") (void (STRef.write false inForHeaderRef))
              else if inCase then
                when (w == "in") (void (STRef.write false inCaseHeaderRef))
              else do
                curLen <- STArray.length curWords
                if curLen == 0 then
                  if w == "for" || w == "select" then
                    void (STRef.write true inForHeaderRef)
                  else if w == "case" then
                    void (STRef.write true inCaseHeaderRef)
                  else if isLeadKeyword w || isEnvAssignment w then
                    pure unit
                  else
                    void (STArray.push w curWords)
                else
                  void (STArray.push w curWords)
      flushCmd
      STArray.unsafeFreeze cmds

hasPipes :: ParsedShell -> Boolean
hasPipes ps = ps.hasPipe

allCommands :: (Command -> Boolean) -> ParsedShell -> Boolean
allCommands check ps = Array.all check ps.presentCommands

noCommands :: (Command -> Boolean) -> ParsedShell -> Boolean
noCommands check = allCommands (not <<< check)

anyCommands :: (Command -> Boolean) -> ParsedShell -> Boolean
anyCommands check ps = Array.any check ps.presentCommands

findCommandIndex :: (Command -> Boolean) -> ParsedShell -> Maybe Int
findCommandIndex check ps = Array.findIndex check ps.presentCommands

findCommandNames :: ParsedShell -> Array String
findCommandNames ps = map _.name ps.presentCommands

cmdHasArgs :: String -> Array String -> Command -> Boolean
cmdHasArgs expectedName = cmdsHaveArgs [ expectedName ]

cmdsHaveArgs :: Array String -> Array String -> Command -> Boolean
cmdsHaveArgs expectedNames expectedArgs cmd
  | notElem cmd.name expectedNames = false
  | otherwise = Array.any (\p -> elem p.arg expectedArgs) cmd.arguments

cmdHasAllArgs :: String -> Array String -> Command -> Boolean
cmdHasAllArgs expectedName = cmdsHaveAllArgs [ expectedName ]

cmdsHaveAllArgs :: Array String -> Array String -> Command -> Boolean
cmdsHaveAllArgs expectedNames expectedArgs cmd
  | notElem cmd.name expectedNames = false
  | otherwise =
      let argStrings = getArgs cmd
      in Array.all (\e -> elem e argStrings) expectedArgs

isRecursiveRemoval :: Array String -> Command -> Boolean
isRecursiveRemoval paths cmd =
  cmd.name == "rm"
    && hasAnyFlag [ "r", "R", "recursive" ] cmd
    && Array.any (\a -> elem a paths) (getArgsNoFlags cmd)

cmdHasPrefixArg :: String -> String -> Command -> Boolean
cmdHasPrefixArg expectedName expectedPrefix cmd
  | expectedName /= cmd.name = false
  | otherwise = Array.any (\p -> startsWith expectedPrefix p.arg) cmd.arguments

getArgs :: Command -> Array String
getArgs cmd = map _.arg cmd.arguments

getAllFlags :: Array CmdPart -> Array CmdPart
getAllFlags = Array.concatMap flagOf
  where
  flagOf p
    | p.arg == "--" || p.arg == "-" = []
    | startsWith "--" p.arg =
        let
          body = CU.drop 2 p.arg
          flagName = case String.indexOf (String.Pattern "=") body of
            Just idx -> CU.take idx body
            Nothing -> body
        in
          [ { arg: flagName, partId: p.partId } ]
    | startsWith "-" p.arg =
        map (\ch -> { arg: CU.singleton ch, partId: p.partId }) (CU.toCharArray (CU.drop 1 p.arg))
    | otherwise = []

getArgsNoFlags :: Command -> Array String
getArgsNoFlags cmd =
  let
    flagIds = Set.fromFoldable (map _.partId cmd.flags)
  in
    map _.arg (Array.filter (\p -> not (Set.member p.partId flagIds)) cmd.arguments)

hasFlag :: String -> Command -> Boolean
hasFlag flag cmd = countFlag flag cmd > 0

countFlag :: String -> Command -> Int
countFlag flag cmd = Array.length (Array.filter (\f -> f.arg == flag) cmd.flags)

hasAnyFlag :: Array String -> Command -> Boolean
hasAnyFlag fs cmd = Array.any (\f -> elem f.arg fs) cmd.flags

hasArg :: String -> Command -> Boolean
hasArg a cmd = Array.any (\p -> p.arg == a) cmd.arguments

dropFlagArg :: Array String -> Command -> Command
dropFlagArg flagsToDrop cmd =
  let
    flagSet = Set.fromFoldable flagsToDrop
    idsToDrop =
      Set.fromFoldable
        ( Array.mapMaybe
            ( \f ->
                if Set.member f.arg flagSet && not (hasInlineValue f.partId) then
                  getValueId f.partId cmd.arguments
                else
                  Nothing
            )
            cmd.flags
        )
    filteredArgs = Array.filter (\a -> not (Set.member a.partId idsToDrop)) cmd.arguments
  in
    cmd { arguments = filteredArgs }
  where
  hasInlineValue fId =
    Array.any (\a -> a.partId == fId && isInline a.arg) cmd.arguments

  isInline a =
    String.contains (String.Pattern "=") a
      || (not (startsWith "--" a) && isAttached a)

  isAttached a =
    let
      rest = CU.toCharArray (CU.drop 1 a)
      afterOther = Array.dropWhile (\c -> notElem (CU.singleton c) flagsToDrop) rest
    in
      Array.length afterOther > 1

getFlagArg :: String -> Command -> Array String
getFlagArg flag cmd =
  let
    idsToGet =
      Set.fromFoldable
        ( Array.mapMaybe
            ( \f ->
                if f.arg == flag then getValueId f.partId cmd.arguments
                else Nothing
            )
            cmd.flags
        )
  in
    map _.arg (Array.filter (\a -> Set.member a.partId idsToGet) cmd.arguments)

getValueId :: Int -> Array CmdPart -> Maybe Int
getValueId fId args =
  foldl
    ( \acc a ->
        if a.partId > fId then
          case acc of
            Nothing -> Just a.partId
            Just cur -> Just (min cur a.partId)
        else
          acc
    )
    Nothing
    args

usingProgram :: String -> ParsedShell -> Boolean
usingProgram prog ps = Array.any (\c -> c.name == prog) ps.presentCommands

isPipInstall :: Command -> Boolean
isPipInstall cmd = isStdPipInstall || isPythonPipInstall
  where
  args = getArgs cmd
  isStdPipInstall =
    startsWith "pip" cmd.name
      && not (startsWith "pipenv" cmd.name)
      && hasSubsequence [ "install" ] args
  isPythonPipInstall =
    startsWith "python" cmd.name
      && hasSubsequence [ "-m", "pip", "install" ] args

-- | Contiguous sublist check (matches Haskell `Data.List.isInfixOf`).
hasSubsequence :: forall a. Eq a => Array a -> Array a -> Boolean
hasSubsequence needle haystack =
  let
    nLen = Array.length needle
    hLen = Array.length haystack
  in
    if nLen == 0 then true
    else if nLen > hLen then false
    else go 0 (hLen - nLen) nLen
  where
  go i maxI nLen
    | i > maxI = false
    | matchAt i 0 nLen = true
    | otherwise = go (i + 1) maxI nLen
  matchAt i j nLen
    | j >= nLen = true
    | unsafePartial (Array.unsafeIndex haystack (i + j)) == unsafePartial (Array.unsafeIndex needle j) =
        matchAt i (j + 1) nLen
    | otherwise = false

startsWith :: String -> String -> Boolean
startsWith pfx s = CU.take (CU.length pfx) s == pfx

splitLines :: String -> Array String
splitLines s =
  if CU.length s == 0 then []
  else
    let
      raw = String.split (String.Pattern "\n") s
    in
      case Array.last raw of
        Just "" -> fromMaybe raw (Array.init raw)
        _ -> raw

splitWords :: String -> Array String
splitWords s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      iRef <- STRef.new 0
      ST.while (map (_ < len) (STRef.read iRef)) do
        i <- STRef.read iRef
        let c = unsafePartial (Array.unsafeIndex cs i)
        if c == ' ' || c == '\t' || c == '\r' || c == '\n' then
          void (STRef.write (i + 1) iRef)
        else do
          let endI = scanNonWs cs len (i + 1)
          _ <- STArray.push (CU.slice i endI s) out
          void (STRef.write endI iRef)
      STArray.unsafeFreeze out
  where
  scanNonWs cs len j
    | j >= len = len
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex cs j)
        in if c == ' ' || c == '\t' || c == '\r' || c == '\n' then j
           else scanNonWs cs len (j + 1)

trimLeft :: String -> String
trimLeft s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    start = go cs len 0
  in
    CU.drop start s
  where
  go cs len i
    | i >= len = len
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex cs i)
        in if c == ' ' || c == '\t' then go cs len (i + 1) else i
