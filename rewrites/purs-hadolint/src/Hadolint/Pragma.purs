module Hadolint.Pragma
  ( parseIgnorePragma
  , parseStageIgnorePragma
  , parseGlobalIgnorePragma
  , parseShellPragma
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as CU

-- | Strip optional `# ...` inline comment after a pragma and trim spaces/tabs.
stripInlineComment :: String -> String
stripInlineComment s =
  case String.indexOf (String.Pattern "#") s of
    Just idx -> trimSpaces (CU.take idx s)
    Nothing -> trimSpaces s

trimSpaces :: String -> String
trimSpaces s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    start = skipLeft cs len 0
    end = skipRight cs len
  in
    if start >= end then "" else CU.slice start end s
  where
  skipLeft cs len i
    | i >= len = len
    | otherwise = case Array.index cs i of
        Just c | isSpaceTab c -> skipLeft cs len (i + 1)
        _ -> i
  skipRight cs i
    | i <= 0 = 0
    | otherwise = case Array.index cs (i - 1) of
        Just c | isSpaceTab c -> skipRight cs (i - 1)
        _ -> i

isSpaceTab :: Char -> Boolean
isSpaceTab c = c == ' ' || c == '\t'

dropSpaces :: String -> String
dropSpaces s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    start = go cs len 0
  in
    CU.drop start s
  where
  go cs len i
    | i >= len = len
    | otherwise = case Array.index cs i of
        Just c | isSpaceTab c -> go cs len (i + 1)
        _ -> i

stripHadolintPrefix :: String -> Maybe String
stripHadolintPrefix comment =
  let
    s = dropSpaces comment
  in
    case String.stripPrefix (String.Pattern "hadolint") s of
      Just rest ->
        case CU.charAt 0 rest of
          Just c | isSpaceTab c -> Just (dropSpaces rest)
          _ -> Nothing
      Nothing -> Nothing

parseIgnoreList :: String -> Maybe (Array String)
parseIgnoreList body =
  case String.stripPrefix (String.Pattern "ignore") body of
    Nothing -> Nothing
    Just afterIgnore ->
      let
        s1 = dropSpaces afterIgnore
      in
        case String.stripPrefix (String.Pattern "=") s1 of
          Nothing -> Nothing
          Just afterEq ->
            let
              cleaned = stripInlineComment afterEq
            in
              if CU.length cleaned == 0 then Nothing
              else
                let
                  parts = map trimSpaces (String.split (String.Pattern ",") cleaned)
                in
                  if Array.length parts > 0 && Array.all isValidRuleCode parts then
                    Just parts
                  else
                    Nothing

isValidRuleCode :: String -> Boolean
isValidRuleCode s =
  CU.length s > 0 && Array.all isRuleChar (CU.toCharArray s)
  where
  isRuleChar c =
    let code = toCharCode c
    in c == 'D' || c == 'L' || c == 'S' || c == 'C' || (code >= 0x30 && code <= 0x39)

parseIgnorePragma :: String -> Maybe (Array String)
parseIgnorePragma comment = do
  body <- stripHadolintPrefix comment
  parseIgnoreList body

parseStageIgnorePragma :: String -> Maybe (Array String)
parseStageIgnorePragma comment = do
  body <- stripHadolintPrefix comment
  afterStage <- String.stripPrefix (String.Pattern "stage") body
  case CU.charAt 0 afterStage of
    Just c | isSpaceTab c -> parseIgnoreList (dropSpaces afterStage)
    _ -> Nothing

parseGlobalIgnorePragma :: String -> Maybe (Array String)
parseGlobalIgnorePragma comment = do
  body <- stripHadolintPrefix comment
  afterGlobal <- String.stripPrefix (String.Pattern "global") body
  case CU.charAt 0 afterGlobal of
    Just c | isSpaceTab c -> parseIgnoreList (dropSpaces afterGlobal)
    _ -> Nothing

parseShellPragma :: String -> Maybe String
parseShellPragma comment = do
  body <- stripHadolintPrefix comment
  afterShell <- String.stripPrefix (String.Pattern "shell") body
  let s1 = dropSpaces afterShell
  afterEq <- String.stripPrefix (String.Pattern "=") s1
  let cleaned = stripInlineComment afterEq
  if CU.length cleaned == 0 || Array.any isShellBreak (CU.toCharArray cleaned) then
    Nothing
  else
    Just cleaned
  where
  isShellBreak c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
