module Test.Main (main) where

import Prelude

import Data.Either (Either(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Dhall (DhallError(..), alphaNormalize, evalFull, hashExpression, judgmentallyEqual, normalize, parse, pretty, typeOf)
import Dhall.Binary (encodeUtf8)
import Dhall.Sha256 (sha256Hex)
import Node.Process as Process

type Counters =
  { passed :: Int
  , failed :: Int
  }

main :: Effect Unit
main = do
  ref <- Ref.new { passed: 0, failed: 0 }
  let
    ok name cond detail =
      if cond then
        void (Ref.modify (\c -> c { passed = c.passed + 1 }) ref)
      else do
        void (Ref.modify (\c -> c { failed = c.failed + 1 }) ref)
        log ("FAIL [" <> name <> "]: " <> detail)

    expectNorm name src expectedNorm = case evalFull src of
      Left err -> ok name false ("unexpected error: " <> show err)
      Right r ->
        let actual = pretty r.normalized
        in ok name (actual == expectedNorm) ("expected `" <> expectedNorm <> "`, got `" <> actual <> "`")

    expectType name src expectedType = case evalFull src of
      Left err -> ok name false ("unexpected error: " <> show err)
      Right r ->
        let actual = pretty r.inferredType
        in ok name (actual == expectedType) ("expected type `" <> expectedType <> "`, got `" <> actual <> "`")

    expectHash name src expectedHash = case evalFull src of
      Left err -> ok name false ("unexpected error: " <> show err)
      Right r ->
        ok name (r.hash == expectedHash) ("expected hash `" <> expectedHash <> "`, got `" <> r.hash <> "`")

    expectTypeError name src = case evalFull src of
      Left (DhallTypeError _) -> ok name true ""
      Left (DhallParseError e) -> ok name false ("expected TypeError, got ParseError: " <> show e)
      Right r -> ok name false ("expected TypeError, but succeeded with: " <> pretty r.normalized)

    expectParseError name src = case parse src of
      Left _ -> ok name true ""
      Right e -> ok name false ("expected ParseError, but parsed: " <> pretty e)

    expectEquiv name srcA srcB expected =
      case parse srcA, parse srcB of
        Right a, Right b ->
          let eqRes = judgmentallyEqual a b
          in ok name (eqRes == expected) ("expected equiv=" <> show expected <> ", got " <> show eqRes)
        _, _ -> ok name false "parse failure in equivalence test"

  -- 1. SHA-256 FIPS 180-4 NIST vectors
  ok "sha256-empty"
    (sha256Hex (encodeUtf8 "") == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
    "empty string SHA-256 mismatch"
  ok "sha256-abc"
    (sha256Hex (encodeUtf8 "abc") == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
    "abc SHA-256 mismatch"
  ok "sha256-448bit"
    (sha256Hex (encodeUtf8 "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
      == "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")
    "multi-block SHA-256 mismatch"

  -- 2. Comments (line + nested block) and whitespace
  expectNorm "comment-line" "-- leading\n1 + 2 -- trailing" "3"
  expectNorm "comment-nested-block" "{- outer {- inner -} still outer -} 40 + 2" "42"
  expectParseError "comment-unclosed" "{- unclosed {- inner -} 1"

  -- 3. Booleans and operators + short-circuit / simplification laws
  expectNorm "bool-ops" "True && False || True == (False != True)" "True"
  expectNorm "bool-if-true" "if True then 10 else 20" "10"
  expectNorm "bool-if-false" "if False then 10 else 20" "20"
  expectNorm "bool-if-eta" "\\(b : Bool) -> if b then True else False" "\\(b : Bool) -> b"
  expectNorm "bool-if-same" "\\(b : Bool) -> if b then 7 else 7" "\\(b : Bool) -> 7"
  expectNorm "bool-and-idemp" "\\(b : Bool) -> b && b" "\\(b : Bool) -> b"
  expectNorm "bool-or-idemp" "\\(b : Bool) -> b || b" "\\(b : Bool) -> b"
  expectNorm "bool-eq-refl" "\\(b : Bool) -> b == b" "\\(b : Bool) -> True"
  expectNorm "bool-ne-refl" "\\(b : Bool) -> b != b" "\\(b : Bool) -> False"

  -- 4. Natural literals, arithmetic, precedence, builtins
  expectNorm "nat-precedence" "1 + 2 * 3 + 4 * 5" "27"
  expectNorm "nat-hex-bin" "0x10 + 0b1010" "26"
  expectNorm "nat-isZero-0" "Natural/isZero 0" "True"
  expectNorm "nat-isZero-5" "Natural/isZero 5" "False"
  expectNorm "nat-even-odd" "Natural/even 42 && Natural/odd 41" "True"
  expectNorm "nat-subtract-normal" "Natural/subtract 3 10" "7"
  expectNorm "nat-subtract-clamp" "Natural/subtract 10 3" "0"
  expectNorm "nat-subtract-zero-sym" "\\(x : Natural) -> Natural/subtract 0 x" "\\(x : Natural) -> x"
  expectNorm "nat-subtract-self-sym" "\\(x : Natural) -> Natural/subtract x x" "\\(x : Natural) -> 0"
  expectNorm "nat-show" "Natural/show 12345" "\"12345\""
  expectNorm "nat-fold-sum" "Natural/fold 10 Natural (\\(n : Natural) -> n + 3) 0" "30"
  expectNorm "nat-build" "Natural/build (\\(n : Type) -> \\(s : n -> n) -> \\(z : n) -> s (s (s z)))" "3"
  expectParseError "nat-leading-zero" "01"

  -- 5. Integer & Double literals & builtins
  expectNorm "int-negate" "Integer/negate +42" "-42"
  expectNorm "int-negate-neg" "Integer/negate -7" "+7"
  expectNorm "int-clamp-pos" "Integer/clamp +99" "99"
  expectNorm "int-clamp-neg" "Integer/clamp -99" "0"
  expectNorm "int-show-pos" "Integer/show +5" "\"+5\""
  expectNorm "int-show-neg" "Integer/show -5" "\"-5\""
  expectNorm "int-to-double" "Integer/toDouble -12" "-12.0"
  expectNorm "nat-to-int" "Natural/toInteger 15" "+15"
  expectNorm "double-show" "Double/show 1.5" "\"1.5\""
  expectNorm "double-inf" "Double/show -Infinity" "\"-Infinity\""
  expectNorm "double-exp" "1.5e2" "150.0"

  -- 6. Text literals, escapes, interpolation, multiline indent stripping, Text/*
  expectNorm "text-escapes" "\"a\\nb\\tc\\\"d\\\\e\\$f\\u0041\\u{1F600}\"" "\"a\\nb\\tc\\\"d\\\\e\\u0024fA\x1F600\""
  expectNorm "text-interp" "let name = \"Dhall\" in \"Hello, ${name}!\"" "\"Hello, Dhall!\""
  expectNorm "text-append" "\"foo\" ++ \"-\" ++ \"bar\"" "\"foo-bar\""
  expectNorm "text-show" "Text/show \"a\\\"b\\$c\\n\"" "\"\\\"a\\\\\\\"b\\\\u0024c\\\\n\\\"\""
  expectNorm "text-replace" "Text/replace \"-\" \"_\" \"a-b-c\"" "\"a_b_c\""
  expectNorm "text-replace-empty" "Text/replace \"\" \"X\" \"abc\"" "\"abc\""
  expectNorm "text-multiline"
    "''\n    line1\n      line2\n    ''${lit}\n    '''q'''\n    ''"
    "\"line1\\n  line2\\n\\u0024{lit}\\n''q''\\n\""

  -- 7. Lists & List/* builtins
  expectNorm "list-append" "[1, 2] # [3, 4]" "[ 1, 2, 3, 4 ]"
  expectNorm "list-empty-append" "([] : List Natural) # [9]" "[ 9 ]"
  expectNorm "list-length" "List/length Natural [10, 20, 30]" "3"
  expectNorm "list-head-some" "List/head Natural [10, 20]" "Some 10"
  expectNorm "list-head-none" "List/head Natural ([] : List Natural)" "None Natural"
  expectNorm "list-last-some" "List/last Natural [10, 20, 30]" "Some 30"
  expectNorm "list-reverse" "List/reverse Natural [1, 2, 3]" "[ 3, 2, 1 ]"
  expectNorm "list-indexed" "List/indexed Text [\"a\", \"b\"]" "[ { index = 0, value = \"a\" }, { index = 1, value = \"b\" } ]"
  expectNorm "list-fold" "List/fold Natural [1, 2, 3, 4] Natural (\\(x : Natural) -> \\(acc : Natural) -> x + acc) 0" "10"
  expectNorm "list-build"
    "List/build Natural (\\(list : Type) -> \\(cons : Natural -> list -> list) -> \\(nil : list) -> cons 1 (cons 2 nil))"
    "[ 1, 2 ]"
  expectParseError "list-empty-unannotated" "[]"

  -- 8. Records, dotted fields, punning, merges `/\`, `//`, `//\\`, `::`, projection, `with`
  expectNorm "record-dotted" "{ a.b = 1, a.c = 2 }" "{ a = { b = 1, c = 2 } }"
  expectNorm "record-punning" "let x = 1 let y = 2 in { x, y }" "{ x = 1, y = 2 }"
  expectNorm "record-prefer" "{ a = 1, b = 2 } // { b = 99, c = 3 }" "{ a = 1, b = 99, c = 3 }"
  expectNorm "record-combine" "{ a = { x = 1 } } /\\ { a = { y = 2 }, b = True }" "{ a = { x = 1, y = 2 }, b = True }"
  expectNorm "record-combine-types" "{ a : Natural } //\\\\ { b : Text }" "{ a : Natural, b : Text }"
  expectNorm "record-completion" "let S = { Type = { a : Natural, b : Bool }, default = { b = True } } in S::{ a = 7 }" "{ a = 7, b = True }"
  expectNorm "record-field" "{ a = 10, b = 20 }.b" "20"
  expectNorm "record-project-fields" "{ a = 1, b = 2, c = 3 }.{ c, a }" "{ a = 1, c = 3 }"
  expectNorm "record-project-type" "let T = { b : Natural } in { a = \"hi\", b = 5 }.(T)" "{ b = 5 }"
  expectNorm "record-with-nested" "{ a = { b = 1, c = 2 } } with a.b = 99" "{ a = { b = 99, c = 2 } }"
  expectNorm "optional-with-some" "(Some 1) with ? = 2" "Some 2"
  expectNorm "optional-with-none" "(None Natural) with ? = 2" "None Natural"

  -- 9. Unions, `merge`, `showConstructor`, `toMap`, `Optional`
  expectNorm "union-merge-payload"
    "let U = < A : Natural | B > in merge { A = \\(n : Natural) -> n * 2, B = 0 } (U.A 21)"
    "42"
  expectNorm "union-merge-empty-alt"
    "let U = < A : Natural | B > in merge { A = \\(n : Natural) -> n * 2, B = 7 } U.B"
    "7"
  expectNorm "optional-merge"
    "merge { Some = \\(n : Natural) -> n + 1, None = 0 } (Some 41)"
    "42"
  expectNorm "show-constructor"
    "let U = < Alpha : Natural | Beta > in showConstructor (U.Alpha 1)"
    "\"Alpha\""
  expectNorm "toMap-record"
    "toMap { b = 2, a = 1 }"
    "[ { mapKey = \"a\", mapValue = 1 }, { mapKey = \"b\", mapValue = 2 } ]"
  expectNorm "toMap-empty"
    "toMap {=} : List { mapKey : Text, mapValue : Natural }"
    "[] : List { mapKey : Text, mapValue : Natural }"

  -- 10. Unicode syntax, backtick labels, De Bruijn `@n`, dependent types & universes
  expectNorm "unicode-lambda-forall"
    "((λ(a : Type) → λ(x : a) → x) : ∀(a : Type) → a → a) Natural 77"
    "77"
  expectNorm "merge-type-return"
    "let U = < A : Type > in merge { A = \\(t : Type) -> t -> t } (U.A Natural)"
    "Natural -> Natural"
  expectNorm "backtick-label" "let `if` = 5 in { `then` = `if` + 1 }.`then`" "6"
  expectNorm "debruijn-shadow" "let x = 1 let x = 10 let x = 100 in x + x@1 + x@2" "111"
  expectType "universe-type" "Natural" "Type"
  expectType "universe-kind" "Type" "Kind"
  expectType "universe-sort" "Kind" "Sort"
  expectType "universe-poly-fn" "\\(a : Type) -> \\(x : a) -> x" "forall (a : Type) -> forall (x : a) -> a"
  expectNorm "assert-eta" "assert : (\\(f : Natural -> Natural) -> \\(x : Natural) -> f x) === (\\(g : Natural -> Natural) -> g)" "assert : (\\(f : Natural -> Natural) -> \\(x : Natural) -> f x) === (\\(g : Natural -> Natural) -> g)"

  -- 11. Alpha-normalization & judgmental equality
  expectEquiv "equiv-alpha" "\\(x : Natural) -> x + 1" "\\(y : Natural) -> y + 1" true
  expectEquiv "equiv-eta" "\\(f : Natural -> Natural) -> \\(x : Natural) -> f x" "\\(g : Natural -> Natural) -> g" true
  expectEquiv "equiv-distinct" "1 + 2" "1 + 3" false

  -- 12. Exact SHA-256 semantic hash vectors verified against upstream Haskell dhall-1.42.3
  expectHash "hash-nat-arith" "1 + 2 * 3"
    "sha256:23844471a9ce229b069298ef8ff967dd089bed974585709ac341075ffa6361d6"
  expectHash "hash-poly-id" "\\(a : Type) -> \\(x : a) -> x"
    "sha256:f78b96792b459cb664f41c6119bd8897dd04353a3343521d436cd82ad71cb4d4"
  expectHash "hash-poly-id-alpha-renamed" "\\(t : Type) -> \\(v : t) -> v"
    "sha256:f78b96792b459cb664f41c6119bd8897dd04353a3343521d436cd82ad71cb4d4"
  expectHash "hash-mixed-record-nan"
    "{ b = True, a = \"hello\\n\\$world\", c = -42, d = 1.5, e = 0.1, f = NaN, g = -0.0 }"
    "sha256:74ecb20a0ea2e76d62a17f8db66089044fd0ee45e4613df2bffbfe651c9dfa40"
  expectHash "hash-natural-fold" "Natural/fold 10 Natural (\\(n : Natural) -> n + 3) 0"
    "sha256:49036d5d861d35d4aff797975a3447ebae71a9057951a03fc810ab8e8e00a498"
  expectHash "hash-list-reverse" "List/reverse Natural [1, 2, 3, 4]"
    "sha256:6c4d0341db2e21f22c75b19ebb8eb2779071fd11b6d9952d7314acc8ea5534fc"
  expectHash "hash-union-merge"
    "let U = < A : Natural | B > in merge { A = \\(n : Natural) -> n + 10, B = 0 } (U.A 5)"
    "sha256:08a74da86922dc277c652b2c95bbcdef67b4ad02ce0f7ab5c777adf53b4fc69b"

  -- 13. Negative typechecker tests (must reject ill-typed Dhall programs!)
  expectTypeError "neg-unbound-var" "foo"
  expectTypeError "neg-sort-untyped" "Sort"
  expectTypeError "neg-add-bool" "1 + True"
  expectTypeError "neg-if-non-bool" "if 1 then True else False"
  expectTypeError "neg-if-branch-mismatch" "if True then 1 else \"hi\""
  expectTypeError "neg-if-kind-sort" "if True then Kind else Kind"
  expectTypeError "neg-app-not-fn" "1 2"
  expectTypeError "neg-app-mismatch" "(\\(x : Natural) -> x) True"
  expectTypeError "neg-annot-mismatch" "1 : Text"
  expectTypeError "neg-let-annot-mismatch" "let x : Text = 1 in x"
  expectTypeError "neg-interp-non-text" "\"val=${1}\""
  expectTypeError "neg-list-heterogeneous" "[1, True]"
  expectTypeError "neg-list-type-not-type" "[Natural]"
  expectTypeError "neg-list-append-mismatch" "[1] # [\"a\"]"
  expectTypeError "neg-some-type" "Some Natural"
  expectTypeError "neg-combine-collision" "{ a = 1 } /\\ { a = 2 }"
  expectTypeError "neg-combine-types-collision" "{ a : Natural } //\\\\ { a : Text }"
  expectTypeError "neg-missing-field" "{ a = 1 }.b"
  expectTypeError "neg-dup-project" "{ a = 1, b = 2 }.{ a, a }"
  expectTypeError "neg-merge-missing-handler" "let U = < A | B > in merge { A = 1 } U.A"
  expectTypeError "neg-merge-unused-handler" "let U = < A > in merge { A = 1, B = 2 } U.A"
  expectTypeError "neg-merge-output-mismatch" "let U = < A | B > in merge { A = 1, B = \"no\" } U.A"
  expectTypeError "neg-merge-dependent-escape" "let U = < A : Type > in merge { A = \\(t : Type) -> \\(x : t) -> x } (U.A Natural)"
  expectTypeError "neg-toMap-heterogeneous" "toMap { a = 1, b = \"x\" }"
  expectTypeError "neg-toMap-empty-no-annot" "toMap {=}"
  expectTypeError "neg-assert-false" "assert : 1 === 2"
  expectTypeError "neg-equiv-type-mismatch" "1 === True"
  expectTypeError "neg-equiv-kind" "Natural === Natural"
  expectTypeError "neg-with-question-record" "{ a = 1 } with ? = 2"
  expectTypeError "neg-with-label-optional" "(Some 1) with a = 2"

  -- Extra alpha-normalization direct structural check
  case parse "\\(foo : Natural) -> foo" of
    Right e ->
      let h1 = hashExpression (alphaNormalize (normalize e))
      in case typeOf e of
        Right t -> ok "typeOf-direct" (pretty t == "forall (foo : Natural) -> Natural") (pretty t <> " / " <> h1)
        Left err -> ok "typeOf-direct" false (show err)
    Left err -> ok "typeOf-direct" false (show err)

  final <- Ref.read ref
  log ("purs-dhall tests: " <> show final.passed <> " passed, " <> show final.failed <> " failed")
  when (final.failed > 0) do
    Process.exit' 1
