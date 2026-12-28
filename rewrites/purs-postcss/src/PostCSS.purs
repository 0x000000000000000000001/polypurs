module PostCSS
  ( module PostCSS.Ast
  , module PostCSS.Tokenizer
  , module PostCSS.Parser
  , module PostCSS.Stringifier
  , module PostCSS.Transform
  , process
  , roundtrip
  ) where

import Data.Either (Either(..))
import PostCSS.Ast
  ( CssSyntaxError(..)
  , Node(..)
  , Position
  , RawValue(..)
  , Root
  , SourceRange
  , formatSyntaxError
  , mkAtRule
  , mkComment
  , mkDecl
  , mkRoot
  , mkRule
  )
import PostCSS.Parser (parse, parseSource)
import PostCSS.Stringifier (stringify, stringifyNode)
import PostCSS.Tokenizer (Token, TokenKind(..), tokenize, tokenKindName)
import PostCSS.Transform
  ( AstStats
  , BenchTransformResult
  , benchTransform
  , minifyWhitespace
  , normalizeImportant
  , resolveCustomProps
  , stripComments
  , vendorPrefix
  , walkStats
  )

-- | Parse CSS, apply a Root transform, and stringify back to CSS.
process :: (Root -> Root) -> String -> Either CssSyntaxError String
process transform css = case parse css of
  Left err -> Left err
  Right root -> Right (stringify (transform root))

-- | Parse CSS and stringify back without modifying the AST.
roundtrip :: String -> Either CssSyntaxError String
roundtrip css = case parse css of
  Left err -> Left err
  Right root -> Right (stringify root)
