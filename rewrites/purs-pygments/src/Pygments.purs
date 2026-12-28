module Pygments
  ( Lexer(..)
  , getLexerByName
  , lex
  , lexWithOptions
  , highlightHtml
  , highlightHtmlWithOptions
  , highlightAnsi
  , highlightAnsiWithOptions
  , module Pygments.Token
  , module Pygments.Formatters.Html
  , module Pygments.Formatters.Ansi
  , module LexerOpts
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Maybe (Maybe(..))
import Data.String as String
import Pygments.Engine (LexerOptions, defaultLexerOptions) as LexerOpts
import Pygments.Engine
  ( buildHtmlTables
  , defaultHtmlTables
  , finishCollectSink
  , finishHtmlSink
  , newCollectSink
  , newHtmlSink
  , preprocessInput
  )
import Pygments.Formatters.Ansi (AnsiOptions, defaultAnsiOptions, formatAnsi, formatAnsiDefault)
import Pygments.Formatters.Html (HtmlOptions, defaultHtmlOptions, escapeHtml, formatHtml, formatHtmlDefault)
import Pygments.Lexers.Javascript (lexJavascript)
import Pygments.Lexers.Json (lexJson)
import Pygments.Lexers.Python (lexPython)
import Pygments.Token
  ( Token
  , TokenType(..)
  , isTokenSubtype
  , parentToken
  , shortClass
  , stringToTokenType
  , tokenName
  )

data Lexer
  = PythonLexer
  | JsonLexer
  | JavascriptLexer

derive instance eqLexer :: Eq Lexer
derive instance ordLexer :: Ord Lexer

instance showLexer :: Show Lexer where
  show = case _ of
    PythonLexer -> "PythonLexer"
    JsonLexer -> "JsonLexer"
    JavascriptLexer -> "JavascriptLexer"

-- | Resolve a lexer by standard Pygments alias (case-insensitive).
getLexerByName :: String -> Maybe Lexer
getLexerByName name =
  case String.toLower name of
    "python" -> Just PythonLexer
    "py" -> Just PythonLexer
    "python3" -> Just PythonLexer
    "py3" -> Just PythonLexer
    "pyi" -> Just PythonLexer
    "sage" -> Just PythonLexer
    "bazel" -> Just PythonLexer
    "starlark" -> Just PythonLexer
    "json" -> Just JsonLexer
    "json-object" -> Just JsonLexer
    "javascript" -> Just JavascriptLexer
    "js" -> Just JavascriptLexer
    "mjs" -> Just JavascriptLexer
    "cjs" -> Just JavascriptLexer
    _ -> Nothing

-- | Tokenize source text using default Pygments Lexer options.
lex :: Lexer -> String -> Array Token
lex = lexWithOptions LexerOpts.defaultLexerOptions

lexWithOptions :: LexerOpts.LexerOptions -> Lexer -> String -> Array Token
lexWithOptions opts lexer raw =
  let
    prep = preprocessInput opts raw
  in
    ST.run do
      sink <- newCollectSink prep.codes
      case lexer of
        PythonLexer -> lexPython sink
        JsonLexer -> lexJson sink
        JavascriptLexer -> lexJavascript sink
      finishCollectSink sink prep.src

-- | Highlight source text to HTML via the decoupled unboxed-span streaming pipeline.
highlightHtml :: Lexer -> String -> String
highlightHtml lexer raw =
  let
    prep = preprocessInput LexerOpts.defaultLexerOptions raw
  in
    ST.run do
      sink <- newHtmlSink prep.codes
      case lexer of
        PythonLexer -> lexPython sink
        JsonLexer -> lexJson sink
        JavascriptLexer -> lexJavascript sink
      finishHtmlSink sink prep.src defaultHtmlTables

highlightHtmlWithOptions :: LexerOpts.LexerOptions -> HtmlOptions -> Lexer -> String -> String
highlightHtmlWithOptions lexOpts htmlOpts lexer raw =
  let
    prep = preprocessInput lexOpts raw
    tables = buildHtmlTables htmlOpts
  in
    ST.run do
      sink <- newHtmlSink prep.codes
      case lexer of
        PythonLexer -> lexPython sink
        JsonLexer -> lexJson sink
        JavascriptLexer -> lexJavascript sink
      finishHtmlSink sink prep.src tables

-- | Highlight source text to 256-color ANSI SGR escape sequences (Terminal256Formatter).
highlightAnsi :: Lexer -> String -> String
highlightAnsi = highlightAnsiWithOptions LexerOpts.defaultLexerOptions defaultAnsiOptions

highlightAnsiWithOptions :: LexerOpts.LexerOptions -> AnsiOptions -> Lexer -> String -> String
highlightAnsiWithOptions lexOpts ansiOpts lexer raw =
  formatAnsi ansiOpts (lexWithOptions lexOpts lexer raw)
