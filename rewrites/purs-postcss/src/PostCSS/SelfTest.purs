module PostCSS.SelfTest
  ( runSelftest
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int.Bits ((.|.))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Node.Process as Process
import PostCSS
  ( CssSyntaxError(..)
  , Node(..)
  , RawValue(..)
  , TokenKind(..)
  , benchTransform
  , formatSyntaxError
  , minifyWhitespace
  , mkAtRule
  , mkComment
  , mkDecl
  , mkRoot
  , mkRule
  , normalizeImportant
  , parse
  , resolveCustomProps
  , roundtrip
  , stringify
  , stripComments
  , tokenize
  , vendorPrefix
  , walkStats
  )
import PostCSS.Ast (bitBefore, bitBetween)

type Suite =
  { passed :: Ref Int
  , failed :: Ref Int
  }

check :: Suite -> String -> Boolean -> Effect Unit
check s name ok =
  if ok then
    Ref.modify_ (_ + 1) s.passed
  else do
    Ref.modify_ (_ + 1) s.failed
    Console.error ("FAIL: " <> name)

checkEq :: forall a. Eq a => Show a => Suite -> String -> a -> a -> Effect Unit
checkEq s name expected actual =
  if expected == actual then
    Ref.modify_ (_ + 1) s.passed
  else do
    Ref.modify_ (_ + 1) s.failed
    Console.error ("FAIL: " <> name <> "\n  expected: " <> show expected <> "\n  actual:   " <> show actual)

checkRoundtrip :: Suite -> String -> String -> Effect Unit
checkRoundtrip s name css =
  case roundtrip css of
    Left err -> do
      Ref.modify_ (_ + 1) s.failed
      Console.error ("FAIL roundtrip (" <> name <> "): " <> formatSyntaxError err)
    Right out ->
      checkEq s ("roundtrip: " <> name) css out

checkError :: Suite -> String -> String -> String -> Int -> Int -> Effect Unit
checkError s name css expectedReason expectedLine expectedCol =
  case parse css of
    Right _ -> do
      Ref.modify_ (_ + 1) s.failed
      Console.error ("FAIL error (" <> name <> "): expected error '" <> expectedReason <> "' but parsed successfully")
    Left (CssSyntaxError e) ->
      if e.reason == expectedReason && e.line == expectedLine && e.column == expectedCol then
        Ref.modify_ (_ + 1) s.passed
      else do
        Ref.modify_ (_ + 1) s.failed
        Console.error
          ( "FAIL error (" <> name <> "): expected (" <> expectedReason <> " @ " <> show expectedLine <> ":" <> show expectedCol
              <> ") got (" <> e.reason <> " @ " <> show e.line <> ":" <> show e.column <> ")"
          )

runSelftest :: Effect Unit
runSelftest = do
  passed <- Ref.new 0
  failed <- Ref.new 0
  let s = { passed, failed }

  -- =========================================================================
  -- 1. Tokenizer tests (20 tests)
  -- =========================================================================
  case tokenize "" of
    Right toks -> checkEq s "tok empty" 0 (Array.length toks)
    Left e -> check s ("tok empty: " <> formatSyntaxError e) false

  case tokenize "  \t\n\r\x0C " of
    Right toks -> checkEq s "tok whitespace" [ TokSpace ] (map _.kind toks)
    Left e -> check s ("tok whitespace: " <> formatSyntaxError e) false

  case tokenize "a { color: red; }" of
    Right toks ->
      checkEq s "tok basic rule kinds"
        [ TokWord, TokSpace, TokOpenCurly, TokSpace, TokWord, TokColon, TokSpace, TokWord, TokSemicolon, TokSpace, TokCloseCurly ]
        (map _.kind toks)
    Left e -> check s ("tok basic rule: " <> formatSyntaxError e) false

  case tokenize "@media (min-width: 768px)" of
    Right toks ->
      checkEq s "tok at-word and brackets"
        [ TokAtWord, TokSpace, TokBrackets ]
        (map _.kind toks)
    Left e -> check s ("tok at-word: " <> formatSyntaxError e) false

  case tokenize "content: \"hello \\\"world\\\"\"" of
    Right toks ->
      checkEq s "tok escaped double string"
        [ TokWord, TokColon, TokSpace, TokString ]
        (map _.kind toks)
    Left e -> check s ("tok double string: " <> formatSyntaxError e) false

  case tokenize "content: 'it\\'s ok'" of
    Right toks ->
      checkEq s "tok escaped single string"
        [ TokWord, TokColon, TokSpace, TokString ]
        (map _.kind toks)
    Left e -> check s ("tok single string: " <> formatSyntaxError e) false

  case tokenize "url(data:image/svg+xml;utf8,<svg/>)" of
    Right toks ->
      checkEq s "tok unquoted url brackets"
        [ TokWord, TokBrackets ]
        (map _.kind toks)
    Left e -> check s ("tok unquoted url: " <> formatSyntaxError e) false

  case tokenize "url(\"a/b.png\")" of
    Right toks ->
      checkEq s "tok quoted url opens paren"
        [ TokWord, TokOpenParen, TokString, TokCloseParen ]
        (map _.kind toks)
    Left e -> check s ("tok quoted url: " <> formatSyntaxError e) false

  case tokenize "url(a\\)b.png)" of
    Right toks ->
      checkEq s "tok url with escaped paren"
        [ "url", "(a\\)b.png)" ]
        (map _.text toks)
    Left e -> check s ("tok url escaped paren: " <> formatSyntaxError e) false

  case tokenize "calc(100% - (10px + 2px))" of
    Right toks ->
      checkEq s "tok nested parens split into open/close"
        [ TokWord, TokOpenParen, TokWord, TokSpace, TokWord, TokSpace, TokOpenParen, TokWord, TokSpace, TokWord, TokSpace, TokWord, TokCloseParen, TokCloseParen ]
        (map _.kind toks)
    Left e -> check s ("tok nested parens: " <> formatSyntaxError e) false

  case tokenize "/* comment */" of
    Right toks ->
      checkEq s "tok comment" [ TokComment ] (map _.kind toks)
    Left e -> check s ("tok comment: " <> formatSyntaxError e) false

  case tokenize "a/*c*/b" of
    Right toks ->
      checkEq s "tok word slash-star boundary"
        [ "a", "/*c*/", "b" ]
        (map _.text toks)
    Left e -> check s ("tok slash-star: " <> formatSyntaxError e) false

  case tokenize "10px/20px" of
    Right toks ->
      checkEq s "tok slash not comment stays word" [ "10px/20px" ] (map _.text toks)
    Left e -> check s ("tok slash word: " <> formatSyntaxError e) false

  case tokenize "\\31 0px" of
    Right toks ->
      checkEq s "tok hex escape consumes trailing space" [ "\\31 ", "0px" ] (map _.text toks)
    Left e -> check s ("tok hex escape: " <> formatSyntaxError e) false

  case tokenize "\\:hover" of
    Right toks ->
      checkEq s "tok escaped colon is single word" [ "\\:", "hover" ] (map _.text toks)
    Left e -> check s ("tok escaped colon: " <> formatSyntaxError e) false

  case tokenize "foo!important" of
    Right toks ->
      checkEq s "tok bang splits word" [ "foo", "!important" ] (map _.text toks)
    Left e -> check s ("tok bang split: " <> formatSyntaxError e) false

  case tokenize "a#b" of
    Right toks ->
      checkEq s "tok hash splits word" [ "a", "#b" ] (map _.text toks)
    Left e -> check s ("tok hash split: " <> formatSyntaxError e) false

  case tokenize "a[data-x=\"1\"]" of
    Right toks ->
      checkEq s "tok brackets attribute"
        [ TokWord, TokOpenSquare, TokWord, TokString, TokCloseSquare ]
        (map _.kind toks)
    Left e -> check s ("tok attr: " <> formatSyntaxError e) false

  case tokenize "a\n  b" of
    Right toks ->
      case Array.index toks 2 of
        Just t -> check s "tok line/col tracking" (t.start.line == 2 && t.start.column == 3 && t.start.offset == 4)
        Nothing -> check s "tok line/col index" false
    Left e -> check s ("tok line/col: " <> formatSyntaxError e) false

  case tokenize "/* unclosed" of
    Left (CssSyntaxError e) -> checkEq s "tok unclosed comment" "Unclosed comment" e.reason
    Right _ -> check s "tok unclosed comment should fail" false

  -- =========================================================================
  -- 2. Roundtrip fidelity tests (45 tests)
  -- =========================================================================
  checkRoundtrip s "empty" ""
  checkRoundtrip s "whitespace only" "  \n\t \n"
  checkRoundtrip s "simple rule" "a { color: red; }"
  checkRoundtrip s "no trailing semi" "a { color: red }"
  checkRoundtrip s "multiple decls" "a {\n  color: red;\n  margin: 0 auto;\n}\n"
  checkRoundtrip s "empty rule" "a {}"
  checkRoundtrip s "empty rule with spaces" "a {   \n  }"
  checkRoundtrip s "nameless empty rule" "{ color: red; }"
  checkRoundtrip s "free semicolon after rule" "a { color: red; };"
  checkRoundtrip s "spaced semicolon after rule" "a { color: red; }  ;"
  checkRoundtrip s "multiple free semicolons" ";; a { color: red; }; ;"
  checkRoundtrip s "comment only" "/* hello */"
  checkRoundtrip s "empty comment" "/**/"
  checkRoundtrip s "whitespace comment" "/*   \n  */"
  checkRoundtrip s "comment inside rule" "a {\n  /* note */\n  color: blue;\n}"
  checkRoundtrip s "comment after last decl no semi" "a { color: red /* tail */ }"
  checkRoundtrip s "comment inside selector" "a /* mid */ b { color: red; }"
  checkRoundtrip s "comment after comma in selector" "a, /* second */ b { color: red; }"
  checkRoundtrip s "comment inside decl between" "a { color /* c */ : /* d */ red; }"
  checkRoundtrip s "comment inside value" "a { margin: 1px /* top */ 2px; }"
  checkRoundtrip s "important standard" "a { color: red !important; }"
  checkRoundtrip s "important uppercase" "a { color: red !IMPORTANT; }"
  checkRoundtrip s "important no space" "a { color: red!important; }"
  checkRoundtrip s "important spaced bang" "a { color: red ! important; }"
  checkRoundtrip s "important with comment" "a { color: red ! /* hi */ important; }"
  checkRoundtrip s "important trailing space" "a { color: red !important  ; }"
  checkRoundtrip s "ie underscore hack" "a { _color: red; *display: inline; }"
  checkRoundtrip s "custom property simple" ":root { --primary: #3b82f6; }"
  checkRoundtrip s "custom property empty value" ":root { --empty: ; }"
  checkRoundtrip s "custom property trailing spaces" ":root { --sp:  foo  ; }"
  checkRoundtrip s "custom property with braces" ":root { --mixin: { color: red; }; }"
  checkRoundtrip s "custom property with comment sibling" ":root { --x: 1 /* c */ }"
  checkRoundtrip s "atrule charset" "@charset \"UTF-8\";\n"
  checkRoundtrip s "atrule import" "@import url(\"theme.css\") screen and (min-width: 400px);"
  checkRoundtrip s "atrule no semi at eof" "@import \"a.css\""
  checkRoundtrip s "atrule trailing spaces at eof" "@import \"a.css\"   "
  checkRoundtrip s "atrule bare at eof" "@charset   "
  checkRoundtrip s "atrule media nested" "@media screen and (min-width: 768px) {\n  .card {\n    display: grid;\n  }\n}"
  checkRoundtrip s "atrule keyframes" "@keyframes spin {\n  0% { transform: rotate(0deg); }\n  100% { transform: rotate(360deg); }\n}"
  checkRoundtrip s "atrule supports" "@supports (display: grid) and (not (gap: 1px)) {\n  .g { display: grid; }\n}"
  checkRoundtrip s "atrule layer statement" "@layer reset, base, components, utilities;"
  checkRoundtrip s "atrule layer block" "@layer utilities {\n  .p-4 { padding: 1rem; }\n}"
  checkRoundtrip s "nested css rules" ".card {\n  color: black;\n  & > .title {\n    font-weight: 700;\n    &:hover { color: blue; }\n  }\n}"
  checkRoundtrip s "data url svg" ".icon { background-image: url(data:image/svg+xml;utf8,<svg xmlns='http://www.w3.org/2000/svg'><circle r='5'/></svg>); }"
  checkRoundtrip s "progid ie filter" ".ie { filter: progid:DXImageTransform.Microsoft.Alpha(opacity=50); }"
  checkRoundtrip s "utf8 bom" "\xFEFFa { color: red; }"
  checkRoundtrip s "unicode content and emoji" ".badge::after { content: \"caf\xE9 \x2605 \x1F680\"; }"
  checkRoundtrip s "escaped tailwind class" ".md\\:w-1\\/2\\! { width: 50%; }"
  checkRoundtrip s "calc and clamp" ".box { width: clamp(16rem, calc(50% - 2rem), 64rem); }"
  checkRoundtrip s "multiline string" ".x { content: \"line1\\\nline2\"; }"
  checkRoundtrip s "atrule without semi before close brace" "@media all { @import \"x.css\" }"
  checkRoundtrip s "multiple decls no semi before comment" "a { --a: 1; --b: 2 /* keep */ }"

  -- =========================================================================
  -- 3. AST structure & property checks (15 tests)
  -- =========================================================================
  case parse "a { _color: red !IMPORTANT; }" of
    Right root ->
      case Array.index root.nodes 0 of
        Just (NodeRule _ ns _ _ _ _ _ _ _ _ _) ->
          case Array.index ns 0 of
            Just (NodeDecl prop val imp bef _ rawImp _ _ _ _) -> do
              checkEq s "ast ie hack prop" "color" prop
              checkEq s "ast ie hack before" " _" bef
              checkEq s "ast important value" "red" val
              checkEq s "ast important bool" true imp
              checkEq s "ast important raw" " !IMPORTANT" rawImp
            _ -> check s "ast decl missing" false
        _ -> check s "ast rule missing" false
    Left e -> check s ("ast parse: " <> formatSyntaxError e) false

  case parse "/*  hello world \n */" of
    Right root ->
      case Array.index root.nodes 0 of
        Just (NodeComment txt _ left right _ _ _) -> do
          checkEq s "ast comment text" "hello world" txt
          checkEq s "ast comment left" "  " left
          checkEq s "ast comment right" " \n " right
        _ -> check s "ast comment missing" false
    Left e -> check s ("ast comment parse: " <> formatSyntaxError e) false

  case parse "@media /* c */ screen { .a { color: red; } }" of
    Right root ->
      case Array.index root.nodes 0 of
        Just (NodeAtRule name params _ _ _ afterName _ _ _ _ _ _) -> do
          checkEq s "ast atrule name" "media" name
          checkEq s "ast atrule params" "screen" params
          checkEq s "ast atrule afterName" " /* c */ " afterName
        _ -> check s "ast atrule missing" false
    Left e -> check s ("ast atrule parse: " <> formatSyntaxError e) false

  case parse "a /* x */ b { color: red; }" of
    Right root ->
      case Array.index root.nodes 0 of
        Just (NodeRule sel _ _ _ _ _ _ rawSel _ _ _) -> do
          checkEq s "ast selector stripped comment" "a  b" sel
          case rawSel of
            Just (RawValue _ raw) -> checkEq s "ast selector raw" "a /* x */ b" raw
            Nothing -> check s "ast selector raw missing" false
        _ -> check s "ast rule missing" false
    Left e -> check s ("ast sel comment: " <> formatSyntaxError e) false

  case parse "a, /* x */ b { color: red; }" of
    Right root ->
      case Array.index root.nodes 0 of
        Just (NodeRule sel _ _ _ _ _ _ _ _ _ _) ->
          checkEq s "ast selector comma comment" "a,  b" sel
        _ -> check s "ast comma rule missing" false
    Left e -> check s ("ast comma comment: " <> formatSyntaxError e) false

  case parse "a { color: red; font-size: 14px !important; /* c */ }" of
    Right root -> do
      let st = walkStats root
      checkEq s "stats rules" 1 st.rules
      checkEq s "stats decls" 2 st.decls
      checkEq s "stats important" 1 st.importantDecls
      checkEq s "stats comments" 1 st.comments
    Left e -> check s ("stats parse: " <> formatSyntaxError e) false

  -- =========================================================================
  -- 4. Synthesized AST & rawCache convention detection tests (8 tests)
  -- =========================================================================
  let
    synthRoot = mkRoot
      [ mkRule ".btn"
          [ mkDecl "color" "white" false
          , mkDecl "padding" "8px 16px" true
          ]
      ]
  checkEq s "synth default stringify"
    ".btn {\n    color: white;\n    padding: 8px 16px !important\n}"
    (stringify synthRoot)

  let
    synthAt = mkRoot
      [ mkAtRule "charset" "\"UTF-8\"" Nothing
      , mkAtRule "media" "screen" (Just [ mkRule "a" [ mkDecl "color" "red" false ] ])
      ]
  checkEq s "synth atrule stringify"
    "@charset \"UTF-8\";\n@media screen {\n    a {\n        color: red\n    }\n}"
    (stringify synthAt)

  let
    synthComment = mkRoot [ mkComment "hi" ]
  checkEq s "synth comment stringify" "/* hi */" (stringify synthComment)

  let
    synthEmptyRule = mkRoot [ mkRule ".empty" [] ]
  checkEq s "synth empty rule stringify" ".empty {}" (stringify synthEmptyRule)

  -- Detect 2-space indent & trailing semicolon from existing rule in AST
  case parse ".a {\n  color: red;\n}" of
    Right root ->
      let
        newRule = mkRule ".b" [ mkDecl "margin" "0" false ]
        root2 = root { nodes = Array.snoc root.nodes newRule }
      in
        checkEq s "rawCache detects 2-space indent and semicolon"
          ".a {\n  color: red;\n}\n.b {\n  margin: 0;\n}"
          (stringify root2)
    Left e -> check s ("rawCache parse: " <> formatSyntaxError e) false

  -- Synthesized decl with explicit before/between
  let
    dExplicit = NodeDecl "display" "flex" false "\n  " ": " "" Nothing (bitBefore .|. bitBetween) 0 0
    rExplicit = mkRoot [ mkRule ".x" [ dExplicit ] ]
  checkEq s "explicit raws decl" ".x {\n  display: flex\n}" (stringify rExplicit)

  -- =========================================================================
  -- 5. Transform plugin tests (10 tests)
  -- =========================================================================
  case parse "/* top */\n.a {\n  /* inner */\n  color: red;\n}" of
    Right root ->
      checkEq s "stripComments" ".a {\n  color: red;\n}" (stringify (stripComments root))
    Left e -> check s ("stripComments parse: " <> formatSyntaxError e) false

  case parse ".a { color: red !IMPORTANT; margin: 0!important; }" of
    Right root ->
      checkEq s "normalizeImportant" ".a { color: red !important; margin: 0 !important; }" (stringify (normalizeImportant root))
    Left e -> check s ("normalizeImportant parse: " <> formatSyntaxError e) false

  case parse ".a {\n  user-select: none;\n  backdrop-filter: blur(8px);\n}" of
    Right root ->
      checkEq s "vendorPrefix adds webkit"
        ".a {\n  -webkit-user-select: none;\n  user-select: none;\n  -webkit-backdrop-filter: blur(8px);\n  backdrop-filter: blur(8px);\n}"
        (stringify (vendorPrefix root))
    Left e -> check s ("vendorPrefix parse: " <> formatSyntaxError e) false

  case parse ".a {\n  -webkit-user-select: none;\n  user-select: none;\n}" of
    Right root ->
      checkEq s "vendorPrefix skips existing"
        ".a {\n  -webkit-user-select: none;\n  user-select: none;\n}"
        (stringify (vendorPrefix root))
    Left e -> check s ("vendorPrefix existing parse: " <> formatSyntaxError e) false

  case parse ":root {\n  --brand: #2563eb;\n  --gap: 1rem;\n}\n.btn {\n  color: var(--brand);\n  padding: var(--gap) var(--unknown);\n}" of
    Right root ->
      checkEq s "resolveCustomProps"
        ":root {\n  --brand: #2563eb;\n  --gap: 1rem;\n}\n.btn {\n  color: #2563eb;\n  padding: 1rem var(--unknown);\n}"
        (stringify (resolveCustomProps root))
    Left e -> check s ("resolveCustomProps parse: " <> formatSyntaxError e) false

  case parse "/* c */\n.a {\n  color: red !important;\n  margin: 0;\n}\n" of
    Right root ->
      checkEq s "minifyWhitespace" ".a{color:red!important;margin:0}" (stringify (minifyWhitespace root))
    Left e -> check s ("minifyWhitespace parse: " <> formatSyntaxError e) false

  case parse "/* note */\n.card {\n  user-select: none !IMPORTANT;\n  color: red;\n}" of
    Right root -> do
      let res = benchTransform root
      checkEq s "benchTransform output"
        ".card {\n  -webkit-user-select: none !important;\n  user-select: none !important;\n  color: red;\n}"
        (stringify res.root)
      checkEq s "benchTransform rules" 1 res.rules
      checkEq s "benchTransform decls" 3 res.decls
      checkEq s "benchTransform important" 2 res.importantDecls
      checkEq s "benchTransform commentsRemoved" 1 res.commentsRemoved
      checkEq s "benchTransform prefixedAdded" 1 res.prefixedAdded
    Left e -> check s ("benchTransform parse: " <> formatSyntaxError e) false

  -- =========================================================================
  -- 6. Malformed CSS error reporting tests (12 tests)
  -- =========================================================================
  checkError s "unclosed block" "a { color: red" "Unclosed block" 1 1
  checkError s "unclosed nested block" "a {\n  b { color: red;\n}" "Unclosed block" 1 1
  checkError s "unexpected close" "a { color: red; }}" "Unexpected }" 1 18
  checkError s "unclosed string" "a { content: \"hello; }" "Unclosed string" 1 14
  checkError s "unclosed comment" "a {\n/* oops" "Unclosed comment" 2 1
  checkError s "unclosed bracket" "a[href=1 { color: red; }" "Unclosed bracket" 1 2
  checkError s "unclosed url bracket" "a { background: url(foo.png; }" "Unclosed bracket" 1 20
  checkError s "unnamed at-rule" "@ { color: red; }" "At-rule without name" 1 1
  checkError s "unknown word" "a { bogus; }" "Unknown word bogus" 1 5
  checkError s "missed semicolon" "a {\n  color: red\n  margin: 0;\n}" "Missed semicolon" 2 13
  checkError s "double colon" "a { color:: red; }" "Double colon" 1 11
  checkError s "error precedence before unclosed comment" "a } /* unclosed" "Unknown word a" 1 1
  checkError s "unexpected close before unclosed comment" "a {} } /* unclosed" "Unexpected }" 1 6

  p <- Ref.read passed
  f <- Ref.read failed
  Console.log ("SELFTEST passed=" <> show p <> " failed=" <> show f)
  if f > 0 then Process.exit' 1 else pure unit
