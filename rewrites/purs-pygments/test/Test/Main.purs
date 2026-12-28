module Test.Main where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Effect (Effect)
import Effect.Console as Console
import Node.Process as Process
import Pygments
  ( Lexer(..)
  , TokenType(..)
  , getLexerByName
  , highlightAnsi
  , highlightHtml
  , isTokenSubtype
  , lex
  , shortClass
  , stringToTokenType
  )

assertEq :: forall a. Eq a => Show a => String -> a -> a -> Effect Boolean
assertEq label expected actual =
  if expected == actual then do
    Console.log ("  PASS: " <> label)
    pure true
  else do
    Console.error ("  FAIL: " <> label)
    Console.error ("    expected: " <> show expected)
    Console.error ("    actual  : " <> show actual)
    pure false

main :: Effect Unit
main = do
  Console.log "Running purs-pygments unit smoke suite..."
  r1 <- assertEq "shortClass Keyword.Namespace" "kn" (shortClass TokKeywordNamespace)
  r2 <- assertEq "shortClass Name.Function.Magic" "fm" (shortClass TokNameFunctionMagic)
  r3 <- assertEq "isTokenSubtype String.Double in Literal" true (isTokenSubtype TokStringDouble TokLiteral)
  r4 <- assertEq "isTokenSubtype Number.Hex in String" false (isTokenSubtype TokNumberHex TokString)
  r5 <- assertEq "stringToTokenType String.Double" TokStringDouble (stringToTokenType "String.Double")
  r6 <- assertEq "getLexerByName aliases" [ Just PythonLexer, Just JsonLexer, Just JavascriptLexer ]
    [ getLexerByName "py3", getLexerByName "JSON", getLexerByName "js" ]
  r7 <- assertEq "Python HTML basic"
    "<div class=\"highlight\"><pre><span></span><span class=\"n\">x</span> <span class=\"o\">=</span> <span class=\"s2\">\"a &amp; b &lt; c &gt; d 'e'\"</span>\n</pre></div>\n"
    (highlightHtml PythonLexer "x = \"a & b < c > d 'e'\"\n")
  r8 <- assertEq "JSON HTML key/value"
    "<div class=\"highlight\"><pre><span></span><span class=\"p\">{</span><span class=\"nt\">\"k\"</span><span class=\"p\">:</span><span class=\"w\"> </span><span class=\"s2\">\"v &amp; &lt; &gt;\"</span><span class=\"p\">}</span>\n</pre></div>\n"
    (highlightHtml JsonLexer "{\"k\": \"v & < >\"}\n")
  r9 <- assertEq "JS HTML template string"
    "<div class=\"highlight\"><pre><span></span><span class=\"kd\">const</span><span class=\"w\"> </span><span class=\"nx\">s</span><span class=\"w\"> </span><span class=\"o\">=</span><span class=\"w\"> </span><span class=\"sb\">`hi </span><span class=\"si\">${</span><span class=\"nx\">x</span><span class=\"si\">}</span><span class=\"sb\">`</span><span class=\"p\">;</span>\n</pre></div>\n"
    (highlightHtml JavascriptLexer "const s = `hi ${x}`;\n")
  r10 <- assertEq "Python ANSI Terminal256"
    "\x1b[38;5;28;01mdef\x1b[39;00m\x1b[38;5;250m \x1b[39m\x1b[38;5;21mf\x1b[39m(x):\n    \x1b[38;5;28;01mreturn\x1b[39;00m x \x1b[38;5;241m+\x1b[39m \x1b[38;5;241m1\x1b[39m\n"
    (highlightAnsi PythonLexer "def f(x):\n    return x + 1\n")
  let pyToks = lex PythonLexer "def foo(x):\n    return x\n"
  r11 <- assertEq "lex returns non-empty tokens" true (CU.length (highlightHtml PythonLexer "x = 1") > 0 && pyToks /= [])
  let allOk = r1 && r2 && r3 && r4 && r5 && r6 && r7 && r8 && r9 && r10 && r11
  if allOk then Console.log "All 11 unit smoke checks passed!"
  else Process.exit' 1
