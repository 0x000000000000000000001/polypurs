module Hadolint.Rule
  ( DLSeverity(..)
  , severityText
  , CheckFailure
  , Rule
  , runRule
  , runRules
  , simpleRule
  , customRule
  , veryCustomRule
  , onbuild
  , foldArguments
  , aliasMustBe
  , archiveFileFormatExtensions
  , dropQuotes
  , hasCacheOrTmpfsMount
  , hasCacheOrTmpfsMountWith
  , isWindowsAbsolute
  , startsWith
  , endsWith
  , isAsciiAlpha
  , isAsciiLower
  , isAsciiUpper
  , isAsciiDigit
  , isAsciiAlphaNum
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as CU
import Hadolint.Ast (Arguments(..), BaseImage(..), Instruction(..), InstructionPos, LineNumber, RunFlags(..), RunMount(..))

data DLSeverity
  = DLErrorC
  | DLWarningC
  | DLInfoC
  | DLStyleC
  | DLIgnoreC

derive instance eqDLSeverity :: Eq DLSeverity
derive instance ordDLSeverity :: Ord DLSeverity

instance showDLSeverity :: Show DLSeverity where
  show = severityText

severityText :: DLSeverity -> String
severityText = case _ of
  DLErrorC -> "error"
  DLWarningC -> "warning"
  DLInfoC -> "info"
  DLStyleC -> "style"
  DLIgnoreC -> "ignore"

type CheckFailure =
  { code :: String
  , severity :: DLSeverity
  , message :: String
  , line :: LineNumber
  }

-- | A rule evaluates a sequence of parsed instructions and emits failures.
type Rule a = Array (InstructionPos a) -> Array CheckFailure

runRule :: forall a. Rule a -> Array (InstructionPos a) -> Array CheckFailure
runRule r instrs = r instrs

runRules :: forall a. Array (Rule a) -> Array (InstructionPos a) -> Array CheckFailure
runRules rules instrs = Array.concatMap (\r -> r instrs) rules

simpleRule
  :: forall a
   . String
  -> DLSeverity
  -> String
  -> (Instruction a -> Boolean)
  -> Rule a
simpleRule code severity message check instrs =
  Array.mapMaybe
    ( \pos ->
        if check pos.instruction then Nothing
        else Just { code, severity, message, line: pos.lineNumber }
    )
    instrs

customRule
  :: forall a s
   . (LineNumber -> { failures :: Array CheckFailure, state :: s } -> Instruction a -> { failures :: Array CheckFailure, state :: s })
  -> s
  -> Rule a
customRule step initState = veryCustomRule step initState _.failures

veryCustomRule
  :: forall a s
   . (LineNumber -> { failures :: Array CheckFailure, state :: s } -> Instruction a -> { failures :: Array CheckFailure, state :: s })
  -> s
  -> ({ failures :: Array CheckFailure, state :: s } -> Array CheckFailure)
  -> Rule a
veryCustomRule step initState finish instrs =
  finish (foldl (\acc pos -> step pos.lineNumber acc pos.instruction) { failures: [], state: initState } instrs)

-- | Unwrap ONBUILD instructions and apply a rule to their inner instructions.
onbuild :: forall a. Rule a -> Rule a
onbuild rule instrs =
  let
    unwrapped =
      Array.mapMaybe
        ( \pos -> case pos.instruction of
            OnBuild inner -> Just { instruction: inner, lineNumber: pos.lineNumber }
            _ -> Nothing
        )
        instrs
  in
    if Array.null unwrapped then [] else rule unwrapped

foldArguments :: forall a b. (a -> b) -> Arguments a -> b
foldArguments f = case _ of
  ArgumentsText a -> f a
  ArgumentsList a -> f a

aliasMustBe :: forall a. (String -> Boolean) -> Instruction a -> Boolean
aliasMustBe predicate = case _ of
  From (BaseImage { alias: Just als }) -> predicate als
  _ -> true

archiveFileFormatExtensions :: Array String
archiveFileFormatExtensions =
  [ ".tar"
  , ".Z"
  , ".bz2"
  , ".gz"
  , ".lz"
  , ".lzma"
  , ".tZ"
  , ".tb2"
  , ".tbz"
  , ".tbz2"
  , ".tgz"
  , ".tlz"
  , ".tpz"
  , ".txz"
  , ".xz"
  ]

dropQuotes :: String -> String
dropQuotes s =
  let
    len = CU.length s
  in
    if len == 0 then s
    else
      let
        cs = CU.toCharArray s
        start = skipQLeft cs len 0
        end = skipQRight cs len
      in
        if start >= end then "" else CU.slice start end s
  where
  isQ c = c == '"' || c == '\''
  skipQLeft cs len i
    | i >= len = len
    | otherwise = case Array.index cs i of
        Just c | isQ c -> skipQLeft cs len (i + 1)
        _ -> i
  skipQRight cs i
    | i <= 0 = 0
    | otherwise = case Array.index cs (i - 1) of
        Just c | isQ c -> skipQRight cs (i - 1)
        _ -> i

hasCacheOrTmpfsMountWith :: String -> RunFlags -> Boolean
hasCacheOrTmpfsMountWith frag (RunFlags { mounts }) =
  Array.any isMatch mounts
  where
  isMatch = case _ of
    CacheMount { target } -> String.contains (String.Pattern frag) target
    TmpfsMount { target } -> String.contains (String.Pattern frag) target
    _ -> false

hasCacheOrTmpfsMount :: RunFlags -> Boolean
hasCacheOrTmpfsMount (RunFlags { mounts }) =
  Array.any isMatch mounts
  where
  isMatch = case _ of
    CacheMount _ -> true
    TmpfsMount _ -> true
    _ -> false

isWindowsAbsolute :: String -> Boolean
isWindowsAbsolute path =
  case CU.charAt 0 path, CU.charAt 1 path of
    Just drive, Just ':' -> isAsciiAlpha drive
    _, _ -> false

startsWith :: String -> String -> Boolean
startsWith pfx s = CU.take (CU.length pfx) s == pfx

endsWith :: String -> String -> Boolean
endsWith sfx s =
  let
    slen = CU.length s
    flen = CU.length sfx
  in
    slen >= flen && CU.drop (slen - flen) s == sfx

isAsciiLower :: Char -> Boolean
isAsciiLower c =
  let code = toCharCode c
  in code >= 0x61 && code <= 0x7A

isAsciiUpper :: Char -> Boolean
isAsciiUpper c =
  let code = toCharCode c
  in code >= 0x41 && code <= 0x5A

isAsciiAlpha :: Char -> Boolean
isAsciiAlpha c = isAsciiLower c || isAsciiUpper c

isAsciiDigit :: Char -> Boolean
isAsciiDigit c =
  let code = toCharCode c
  in code >= 0x30 && code <= 0x39

isAsciiAlphaNum :: Char -> Boolean
isAsciiAlphaNum c = isAsciiAlpha c || isAsciiDigit c
