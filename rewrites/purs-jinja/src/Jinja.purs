module Jinja
  ( module Jinja.Ast
  , module Jinja.Value
  , module Jinja.Compiler
  , module Jinja.Eval
  , renderString
  , renderStringWith
  ) where

import Prelude

import Data.Either (Either)
import Jinja.Ast (BinOp(..), CompiledEnv, CompiledTemplate, Expr(..), Literal(..), MacroDef, Node(..), Template, UnaryOp(..))
import Jinja.Compiler (compileEnv, compileSingle)
import Jinja.Eval (renderCompiled)
import Jinja.Value (JVal(..), LoopState, MacroClosure, escapeHtml, isTruthy, mkDict, valToJson, valToString)

-- | Compile and render a single template string with autoescape enabled.
renderString :: String -> JVal -> Either String String
renderString = renderStringWith true

-- | Compile and render a single template string with explicit autoescape flag.
renderStringWith :: Boolean -> String -> JVal -> Either String String
renderStringWith autoescape src ctx = do
  env <- compileSingle autoescape src
  renderCompiled env "__main__" ctx
