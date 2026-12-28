module Hadolint
  ( LintResult
  , lintString
  , lintFile
  , module ReExports
  ) where

import Prelude

import Data.Either (Either)
import Hadolint.Parser (ParseError, parseDockerfileWithShell)
import Hadolint.Parser (ParseError) as ReExports
import Hadolint.Rule (CheckFailure)
import Hadolint.Rules (Config, analyze)
import Hadolint.Rules (Config, defaultConfig, ruleCount) as ReExports

type LintResult =
  { fileName :: String
  , result :: Either ParseError (Array CheckFailure)
  }

lintString :: Config -> String -> Either ParseError (Array CheckFailure)
lintString cfg src = map (analyze cfg) (parseDockerfileWithShell src)

lintFile :: Config -> String -> String -> LintResult
lintFile cfg fileName src =
  { fileName
  , result: lintString cfg src
  }
