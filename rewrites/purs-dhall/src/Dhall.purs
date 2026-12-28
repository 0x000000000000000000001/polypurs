-- | Top-level public API for `purs-dhall`: full Dhall pipeline
-- | (`parse -> typeOf -> normalize -> alphaNormalize -> encodeExpression -> hashExpression`).
module Dhall
  ( DhallError(..)
  , EvalResult
  , evalFull
  , module Dhall.Binary
  , module Dhall.Normalize
  , module Dhall.Parser
  , module Dhall.Pretty
  , module Dhall.Syntax
  , module Dhall.TypeCheck
  ) where

import Prelude

import Data.Either (Either(..))
import Dhall.Binary (encodeExpression, hashExpression)
import Dhall.Normalize (alphaNormalize, judgmentallyEqual, normalize)
import Dhall.Parser (ParseError(..), parse)
import Dhall.Pretty (pretty)
import Dhall.Syntax (Expr(..))
import Dhall.TypeCheck (TypeError(..), typeOf)

data DhallError
  = DhallParseError ParseError
  | DhallTypeError TypeError

derive instance Eq DhallError

instance Show DhallError where
  show (DhallParseError e) = show e
  show (DhallTypeError e) = show e

type EvalResult =
  { normalized :: Expr
  , alphaNormalized :: Expr
  , inferredType :: Expr
  , cborBytes :: Array Int
  , hash :: String
  }

-- | Run the full Dhall semantic pipeline:
-- | 1. Parse source text
-- | 2. Typecheck (dependent bidirectional inference + universe & conversion checks)
-- | 3. Beta-normalize via NbE
-- | 4. Alpha-normalize (canonical `_` / `_@n` variable renaming)
-- | 5. Canonical CBOR binary encode + SHA-256 semantic hash (`sha256:...`)
evalFull :: String -> Either DhallError EvalResult
evalFull src = do
  expr <- case parse src of
    Left err -> Left (DhallParseError err)
    Right e -> Right e
  inferredType <- case typeOf expr of
    Left err -> Left (DhallTypeError err)
    Right t -> Right t
  let normalized = normalize expr
  let alphaNormalized = alphaNormalize normalized
  let cborBytes = encodeExpression alphaNormalized
  let hash = hashExpression alphaNormalized
  Right
    { normalized
    , alphaNormalized
    , inferredType
    , cborBytes
    , hash
    }
