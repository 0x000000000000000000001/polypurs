module Acorn
  ( module Acorn.Ast
  , module Acorn.Parser
  , module Acorn.Json
  , module Acorn.Tokenizer
  , formatParseError
  ) where

import Prelude

import Acorn.Ast (AstArena, AstDigest, ParseError, SourceOptions, computeAstDigest, nodeTypeName)
import Acorn.Json (astToJson)
import Acorn.Parser (parse, parseModule, parseScript)
import Acorn.Tokenizer (RawToken, tokenize)

formatParseError :: ParseError -> String
formatParseError err = err.message <> " (pos " <> show err.pos <> ")"
