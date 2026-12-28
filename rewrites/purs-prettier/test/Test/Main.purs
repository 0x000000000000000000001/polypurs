module Test.Main
  ( main
  , jsonCases
  , jsCases
  ) where

import Prelude hiding (join)

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.String.Common as SC
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Console (log)
import Partial.Unsafe (unsafeCrashWith)
import Prettier.Doc
  ( Doc
  , EndOfLine(..)
  , PrintOptions
  , addAlignmentToDoc
  , align
  , alignString
  , breakParent
  , canBreak
  , concat
  , conditionalGroup
  , conditionalGroupWith
  , dedent
  , dedentToRoot
  , empty
  , fill
  , getStringWidth
  , group
  , groupBreak
  , groupWith
  , hardline
  , hardlineWithoutBreakParent
  , ifBreak
  , ifBreakId
  , indent
  , indentIfBreak
  , join
  , label
  , line
  , lineSuffix
  , lineSuffixBoundary
  , literalline
  , literallineWithoutBreakParent
  , markAsRoot
  , printDocToString
  , removeLines
  , replaceEndOfLine
  , softline
  , stripTrailingHardline
  , text
  , trim
  , willBreak
  )
import Prettier.Js (formatJsWith, normalizeProgramForEq, parseJs)
import Prettier.Json (formatJsonWith, parseJson)

type CaseResult =
  { passed :: Int
  , failed :: Int
  , failures :: Array String
  }

type NamedInput =
  { name :: String
  , src :: String
  }

opts :: Int -> PrintOptions
opts pw = { printWidth: pw, tabWidth: 2, useTabs: false, endOfLine: EolLF }

optsTabs :: Int -> PrintOptions
optsTabs pw = { printWidth: pw, tabWidth: 2, useTabs: true, endOfLine: EolLF }

optsEol :: Int -> EndOfLine -> PrintOptions
optsEol pw eol = { printWidth: pw, tabWidth: 2, useTabs: false, endOfLine: eol }

-- =============================================================================
-- Suite 1: Full Doc IR Engine Conformance Cases
-- =============================================================================

type DocCase =
  { name :: String
  , options :: PrintOptions
  , doc :: Doc
  , expected :: String
  }

docIrCases :: Array DocCase
docIrCases =
  [ { name: "doc/empty"
    , options: opts 80
    , doc: empty
    , expected: ""
    }
  , { name: "doc/text-plain"
    , options: opts 80
    , doc: text "hello world"
    , expected: "hello world"
    }
  , { name: "doc/group-flat"
    , options: opts 20
    , doc: group (concat [ text "[", indent (concat [ softline, text "a,", line, text "b" ]), softline, text "]" ])
    , expected: "[a, b]"
    }
  , { name: "doc/group-break"
    , options: opts 5
    , doc: group (concat [ text "[", indent (concat [ softline, text "a,", line, text "b" ]), softline, text "]" ])
    , expected: "[\n  a,\n  b\n]"
    }
  , { name: "doc/group-exact-boundary"
    , options: opts 6
    , doc: group (concat [ text "[", indent (concat [ softline, text "a,", line, text "b" ]), softline, text "]" ])
    , expected: "[a, b]"
    }
  , { name: "doc/group-force-break"
    , options: opts 80
    , doc: groupBreak (concat [ text "a", line, text "b" ])
    , expected: "a\nb"
    }
  , { name: "doc/hardline-propagates-break"
    , options: opts 80
    , doc: group (concat [ text "a", line, group (concat [ text "b", hardline, text "c" ]) ])
    , expected: "a\nb\nc"
    }
  , { name: "doc/hardline-no-break-parent"
    , options: opts 80
    , doc: group (concat [ text "a", line, text "b", hardlineWithoutBreakParent, text "c" ])
    , expected: "a b\nc"
    }
  , { name: "doc/breakParent-propagates"
    , options: opts 80
    , doc: group (concat [ text "outer(", group (concat [ text "inner", breakParent ]), line, text "tail)" ])
    , expected: "outer(inner\ntail)"
    }
  , { name: "doc/conditionalGroup-state0"
    , options: opts 20
    , doc: conditionalGroup [ text "short(a, b)", concat [ text "mid(", indent (concat [ hardline, text "a, b" ]), hardline, text ")" ], text "long" ]
    , expected: "short(a, b)"
    }
  , { name: "doc/conditionalGroup-state1"
    , options: opts 10
    , doc: conditionalGroup [ text "short(a, b)", concat [ text "mid(", indent (concat [ hardline, text "a, b" ]), hardline, text ")" ], text "fallback" ]
    , expected: "mid(\n  a, b\n)"
    }
  , { name: "doc/conditionalGroup-state2-fallback"
    , options: opts 3
    , doc: conditionalGroup [ text "short(a, b)", text "medium", concat [ text "f(", indent (concat [ hardline, text "x" ]), hardline, text ")" ] ]
    , expected: "f(\n  x\n)"
    }
  , { name: "doc/conditionalGroup-blocks-break-propagation"
    , options: opts 80
    , doc: group (concat [ text "head", line, conditionalGroup [ text "flat", concat [ text "a", hardline, text "b" ] ] ])
    , expected: "head flat"
    }
  , { name: "doc/conditionalGroup-explicit-shouldBreak"
    , options: opts 80
    , doc: group (concat [ text "head", line, conditionalGroupWith { id: Nothing, shouldBreak: true } [ text "flat", concat [ text "a", hardline, text "b" ] ] ])
    , expected: "head\na\nb"
    }
  , { name: "doc/indent-and-dedent"
    , options: opts 80
    , doc: indent (concat [ text "a", hardline, indent (concat [ text "b", hardline, dedent (concat [ text "c", hardline, text "d" ]) ]) ])
    , expected: "a\n  b\n    c\n  d"
    }
  , { name: "doc/align-spaces"
    , options: opts 80
    , doc: align 4 (concat [ text "a", hardline, text "b" ])
    , expected: "a\n    b"
    }
  , { name: "doc/align-string"
    , options: opts 80
    , doc: alignString " * " (concat [ text "line1", hardline, text "line2" ])
    , expected: "line1\n * line2"
    }
  , { name: "doc/markAsRoot-dedentToRoot-literalline"
    , options: opts 80
    , doc: indent (concat [ text "x", hardline, markAsRoot (indent (concat [ text "m", hardline, dedentToRoot (concat [ text "r", literalline, text "lit" ]) ])) ])
    , expected: "x\n  m\n    r\nlit"
    }
  , { name: "doc/markAsRoot-literalline"
    , options: opts 80
    , doc: indent (concat [ text "x", hardline, markAsRoot (indent (concat [ text "m", literalline, text "lit" ])) ])
    , expected: "x\n  m\n  lit"
    }
  , { name: "doc/markAsRoot-dedentToRoot-hardline"
    , options: opts 80
    , doc: indent (concat [ text "x", hardline, markAsRoot (indent (concat [ text "m", hardline, dedentToRoot (concat [ text "r", hardline, text "after" ]) ])) ])
    , expected: "x\n  m\n    r\n  after"
    }
  , { name: "doc/literalline-no-trim"
    , options: opts 80
    , doc: concat [ text "keep   ", literallineWithoutBreakParent, text "next" ]
    , expected: "keep   \nnext"
    }
  , { name: "doc/hardline-trims-trailing-ws"
    , options: opts 80
    , doc: concat [ text "strip   ", hardline, text "next" ]
    , expected: "strip\nnext"
    }
  , { name: "doc/trim-explicit"
    , options: opts 80
    , doc: concat [ text "abc", text "   ", text "\t ", trim, text "!" ]
    , expected: "abc!"
    }
  , { name: "doc/ifBreak-local-flat"
    , options: opts 20
    , doc: group (concat [ text "a", ifBreak (text ",") empty, line, text "b" ])
    , expected: "a b"
    }
  , { name: "doc/ifBreak-local-break"
    , options: opts 2
    , doc: group (concat [ text "a", ifBreak (text ",") empty, line, text "b" ])
    , expected: "a,\nb"
    }
  , { name: "doc/ifBreak-groupId-and-indentIfBreak-break"
    , options: opts 10
    , doc: concat
        [ groupWith { id: Just 1, shouldBreak: false } (concat [ text "head", line, text "long_token" ])
        , indentIfBreak 1 false (concat [ hardline, ifBreakId 1 (text "BROKEN") (text "FLAT") ])
        ]
    , expected: "head\nlong_token\n  BROKEN"
    }
  , { name: "doc/ifBreak-groupId-and-indentIfBreak-flat"
    , options: opts 80
    , doc: concat
        [ groupWith { id: Just 1, shouldBreak: false } (concat [ text "head", line, text "long_token" ])
        , indentIfBreak 1 false (concat [ hardline, ifBreakId 1 (text "BROKEN") (text "FLAT") ])
        ]
    , expected: "head long_token\nFLAT"
    }
  , { name: "doc/indentIfBreak-negated"
    , options: opts 80
    , doc: concat
        [ groupWith { id: Just 2, shouldBreak: false } (concat [ text "a", line, text "b" ])
        , indentIfBreak 2 true (concat [ hardline, text "indented-when-flat" ])
        ]
    , expected: "a b\n  indented-when-flat"
    }
  , { name: "doc/fill-wraps-lines"
    , options: opts 10
    , doc: fill [ text "aa", line, text "bb", line, text "cc", line, text "dd", line, text "ee" ]
    , expected: "aa bb cc\ndd ee"
    }
  , { name: "doc/fill-single-item"
    , options: opts 10
    , doc: fill [ text "only" ]
    , expected: "only"
    }
  , { name: "doc/fill-two-items"
    , options: opts 10
    , doc: fill [ text "first", line ]
    , expected: "first "
    }
  , { name: "doc/fill-nested-group-breaks-individually"
    , options: opts 6
    , doc: fill [ group (concat [ text "1234", line, text "5678" ]), line, text "xy" ]
    , expected: "1234\n5678\nxy"
    }
  , { name: "doc/lineSuffix-flushed-before-newline"
    , options: opts 80
    , doc: concat [ text "a", lineSuffix (text " // c1"), text ";", hardline, text "b" ]
    , expected: "a; // c1\nb"
    }
  , { name: "doc/lineSuffix-multiple-preserves-order"
    , options: opts 80
    , doc: concat [ text "a", lineSuffix (text " /*1*/"), lineSuffix (text " //2"), text ";", hardline, text "b" ]
    , expected: "a; /*1*/ //2\nb"
    }
  , { name: "doc/lineSuffix-eof-flush"
    , options: opts 80
    , doc: concat [ text "a", lineSuffix (text " // eof"), text ";" ]
    , expected: "a; // eof"
    }
  , { name: "doc/lineSuffixBoundary-forces-break"
    , options: opts 80
    , doc: group (concat [ text "a", lineSuffix (text " // comment"), lineSuffixBoundary, text ";", hardline, text "b" ])
    , expected: "a // comment\n;\nb"
    }
  , { name: "doc/useTabs-indent-and-align"
    , options: optsTabs 80
    , doc: indent (concat [ text "a", hardline, align 3 (concat [ text "b", hardline, indent (concat [ text "c", hardline, text "d" ]) ]) ])
    , expected: "a\n\tb\n\t   c\n\t\t\td"
    }
  , { name: "doc/addAlignmentToDoc"
    , options: opts 80
    , doc: addAlignmentToDoc (concat [ text "a", hardline, text "b" ]) 5 2
    , expected: "a\n     b"
    }
  , { name: "doc/eol-crlf"
    , options: optsEol 80 EolCRLF
    , doc: concat [ text "a", hardline, text "b\nc" ]
    , expected: "a\r\nb\r\nc"
    }
  , { name: "doc/eol-cr"
    , options: optsEol 80 EolCR
    , doc: concat [ text "a", hardline, text "b" ]
    , expected: "a\rb"
    }
  , { name: "doc/unicode-cjk-width-breaks"
    , options: opts 12
    , doc: group (concat [ text "[", indent (concat [ softline, text "日本語,", line, text "漢字" ]), softline, text "]" ])
    , expected: "[\n  日本語,\n  漢字\n]"
    }
  , { name: "doc/unicode-cjk-width-fits"
    , options: opts 14
    , doc: group (concat [ text "[", indent (concat [ softline, text "日本語,", line, text "漢字" ]), softline, text "]" ])
    , expected: "[日本語, 漢字]"
    }
  , { name: "doc/label-transparent"
    , options: opts 20
    , doc: label "tag" (group (concat [ text "hello", line, text "world" ]))
    , expected: "hello world"
    }
  , { name: "doc/join-helper"
    , options: opts 80
    , doc: join (text ", ") [ text "x", text "y", text "z" ]
    , expected: "x, y, z"
    }
  , { name: "doc/fill-mustBeFlat-breaking-inner-group-prefix"
    , options: opts 80
    , doc: fill [ concat [ ifBreak (text "B") (text "F"), group (concat [ text "x", hardline, text "y" ]) ], line, text "z" ]
    , expected: "Bx\ny\nz"
    }
  , { name: "doc/fill-mustBeFlat-breaking-inner-group-suffix"
    , options: opts 80
    , doc: fill [ concat [ group (concat [ text "a", hardline, text "b" ]), ifBreak (text "B") (text "F") ], line, text "c" ]
    , expected: "a\nbB\nc"
    }
  , { name: "doc/hardlineNoBreak-remeasure-flat-narrow"
    , options: opts 10
    , doc: group (concat [ text "a", hardlineWithoutBreakParent, group (concat [ text "123456", line, text "789012" ]) ])
    , expected: "a\n123456\n789012"
    }
  , { name: "doc/hardlineNoBreak-remeasure-flat-wide"
    , options: opts 20
    , doc: group (concat [ text "a", hardlineWithoutBreakParent, group (concat [ text "123456", line, text "789012" ]) ])
    , expected: "a\n123456 789012"
    }
  , { name: "doc/multiline-text-pos-reset"
    , options: opts 20
    , doc: concat [ text "line1_long_prefix\n  line2\n", group (concat [ text "a +", line, text "b" ]) ]
    , expected: "line1_long_prefix\n  line2\na + b"
    }
  , { name: "doc/multiline-text-fits-first-line"
    , options: opts 10
    , doc: group (concat [ text "ok\nvery_long_second_line_over_width", line, text "tail" ])
    , expected: "ok\nvery_long_second_line_over_width tail"
    }
  ]

-- =============================================================================
-- Suite 2: JSON Formatting Conformance Cases (51 cases x 4 printWidths = 204 checks)
-- =============================================================================

jsonCases :: Array NamedInput
jsonCases =
  [ { name: "json/null", src: "null" }
  , { name: "json/true", src: "true" }
  , { name: "json/false", src: "false" }
  , { name: "json/int-zero", src: "0" }
  , { name: "json/neg-zero", src: "-0" }
  , { name: "json/int-positive", src: "42" }
  , { name: "json/int-negative", src: "-123456" }
  , { name: "json/float-dot-zero", src: "1.0" }
  , { name: "json/float-trailing-zeros", src: "1.00" }
  , { name: "json/float-trim-zero", src: "1.50" }
  , { name: "json/exp-plus", src: "1e+10" }
  , { name: "json/exp-upper-neg-leading-zero", src: "1E-05" }
  , { name: "json/exp-zero-drop", src: "1e0" }
  , { name: "json/exp-zero-plus-drop", src: "0e+0" }
  , { name: "json/exp-full-norm", src: "-1.50E+02" }
  , { name: "json/small-decimal", src: "0.000001" }
  , { name: "json/string-empty", src: "\"\"" }
  , { name: "json/string-escapes", src: "\"hello\\nworld\\t\\r\\\\\\\"\\/\\u0041\"" }
  , { name: "json/string-unicode-cjk", src: "\"café 日本語 テスト\"" }
  , { name: "json/empty-array", src: "[]" }
  , { name: "json/empty-object", src: "{}" }
  , { name: "json/single-elem-array", src: "[1]" }
  , { name: "json/two-elem-num-array", src: "[1,2]" }
  , { name: "json/concise-num-array-15", src: "[1,2,3,4,5,6,7,8,9,10,11,12,13,14,15]" }
  , { name: "json/concise-num-array-mixed-nums", src: "[-1, 2.5, 3e10, 4, 5, 6, 7, 8, 9, 10]" }
  , { name: "json/string-array", src: "[\"alpha\",\"beta\",\"gamma\",\"delta\",\"epsilon\"]" }
  , { name: "json/bool-null-array", src: "[true,false,null,true,false,null,true]" }
  , { name: "json/mixed-type-array", src: "[1, \"a\", 2, \"b\", 3, \"c\", 4]" }
  , { name: "json/nested-array-single", src: "[[1,2]]" }
  , { name: "json/nested-array-multi-breaks", src: "[[1,2],[3,4]]" }
  , { name: "json/nested-array-matrix-3x2", src: "[[1,2],[3,4],[5,6]]" }
  , { name: "json/nested-array-singletons", src: "[[1],[2],[3]]" }
  , { name: "json/nested-array-uneven", src: "[[1,2],[3]]" }
  , { name: "json/nested-empty-arrays", src: "[[],[]]" }
  , { name: "json/array-single-prop-objs", src: "[{\"a\":1},{\"b\":2}]" }
  , { name: "json/array-multi-prop-objs-breaks", src: "[{\"a\":1,\"b\":2},{\"c\":3,\"d\":4}]" }
  , { name: "json/array-mixed-obj-and-arr", src: "[{\"a\":1,\"b\":2},[1,2]]" }
  , { name: "json/object-single-prop-multiline-in", src: "{\"a\":\n1}" }
  , { name: "json/object-flat-nested", src: "{\"a\":1,\"b\":[1,2,3],\"c\":{}}" }
  , { name: "json/object-four-props", src: "{\"a\":1,\"b\":2,\"c\":3,\"d\":4}" }
  , { name: "json/object-nested-mixed", src: "{\"emptyArr\":[],\"emptyObj\":{},\"nested\":{\"x\":true,\"y\":null,\"z\":\"hello\\nworld\"}}" }
  , { name: "json/object-long-keys-fill", src: "{\"long_key_name_one\": [1, 2, 3, 4, 5, 6, 7, 8], \"long_key_name_two\": {\"nested\": true}}" }
  , { name: "json/deep-object-4", src: "{\"a\":{\"b\":{\"c\":{\"d\":[1,2,3,4]}}}}" }
  , { name: "json/package-json-style", src: "{\"name\":\"purs-prettier\",\"version\":\"1.0.0\",\"private\":true,\"scripts\":{\"build\":\"spago build\",\"test\":\"./test.sh\"},\"keywords\":[\"purescript\",\"prettier\",\"formatter\"]}" }
  , { name: "json/api-response-payload", src: "{\"users\":[{\"id\":1,\"name\":\"Alice\",\"roles\":[\"admin\",\"dev\"]},{\"id\":2,\"name\":\"Bob\",\"roles\":[\"viewer\"]}],\"meta\":{\"version\":2,\"counts\":[10,20,30,40,50,60,70,80,90,100]}}" }
  , { name: "json/object-multiline-preserve", src: "{\n  \"a\": 1,\n  \"b\": 2\n}\n" }
  , { name: "json/object-multiline-crlf", src: "{\r\n  \"a\": 1,\r\n  \"b\": 2\r\n}\r\n" }
  , { name: "json/object-multiline-single-prop", src: "{\n  \"a\": 1\n}\n" }
  , { name: "json/object-multiline-empty", src: "{\n}\n" }
  , { name: "json/object-newline-after-first-key", src: "{ \"a\": 1,\n  \"b\": 2 }" }
  , { name: "json/object-nested-multiline", src: "{\"x\": {\n\"a\": 1}}" }
  ]

invalidJsonCases :: Array NamedInput
invalidJsonCases =
  [ { name: "json-err/empty", src: "" }
  , { name: "json-err/leading-zero", src: "01" }
  , { name: "json-err/trailing-comma-arr", src: "[1, 2,]" }
  , { name: "json-err/trailing-comma-obj", src: "{\"a\": 1,}" }
  , { name: "json-err/unquoted-key", src: "{a: 1}" }
  , { name: "json-err/unterminated-str", src: "\"abc" }
  , { name: "json-err/bad-escape", src: "\"\\x41\"" }
  , { name: "json-err/bad-unicode", src: "\"\\u12G4\"" }
  , { name: "json-err/trailing-garbage", src: "{} []" }
  , { name: "json-err/unterminated-arr", src: "[1, 2" }
  ]

-- =============================================================================
-- Suite 3: JS/TS Formatting Conformance Cases (127 cases x 4 printWidths = 508 checks)
-- =============================================================================

jsCases :: Array NamedInput
jsCases =
  -- Imports (8)
  [ { name: "js/import-named-short", src: "import {a,b,c} from \"mod\";" }
  , { name: "js/import-named-long", src: "import { alphaValue, betaValue, gammaValue, deltaValue, epsilonValue } from \"./constants\";" }
  , { name: "js/import-named-alias", src: "import { foo as bar, baz as qux } from \"./helpers\";" }
  , { name: "js/import-default", src: "import React from \"react\";" }
  , { name: "js/import-default-and-named", src: "import React, { useState, useEffect } from \"react\";" }
  , { name: "js/import-namespace", src: "import * as utils from \"./utils\";" }
  , { name: "js/import-type", src: "import type { User, Role, Permission } from \"./types\";" }
  , { name: "js/import-side-effect", src: "import \"./polyfills\";" }
  -- Exports (7)
  , { name: "js/export-named", src: "export { alpha, beta as b, gamma };" }
  , { name: "js/export-reexport", src: "export { foo, bar, baz } from \"./module\";" }
  , { name: "js/export-const", src: "export const VERSION = \"3.9.4\";" }
  , { name: "js/export-function", src: "export function add(a: number, b: number): number { return a + b; }" }
  , { name: "js/export-default-expr", src: "export default createApp({ debug: true, port: 3000 });" }
  , { name: "js/export-default-fn", src: "export default function main(args: string[]): void { return; }" }
  , { name: "js/export-type-named", src: "export type { Config, Options } from \"./config\";" }
  -- Variables & Destructuring (7)
  , { name: "js/var-const-typed", src: "const count: number = 42;" }
  , { name: "js/var-let-no-init", src: "let pending: string;" }
  , { name: "js/var-destruct-obj", src: "const { a, b: renamed = 10, ...rest } = source;" }
  , { name: "js/var-destruct-obj-long", src: "const { firstName, lastName, emailAddress, phoneNumber } = profile;" }
  , { name: "js/var-destruct-arr", src: "const [head, second, ...tail] = items;" }
  , { name: "js/var-destruct-nested", src: "const { user: { id, name }, active = true } = response;" }
  , { name: "js/var-multi-decl", src: "let a = 1, b = 2, c = 3;" }
  -- Functions (6)
  , { name: "js/fn-basic", src: "function greet(name: string): string { return `Hello, ${name}!`; }" }
  , { name: "js/fn-async", src: "async function fetchData(url: string, retries = 3): Promise<string> { return await get(url, retries); }" }
  , { name: "js/fn-generic", src: "function identity<T>(value: T): T { return value; }" }
  , { name: "js/fn-rest-and-optional", src: "function log(prefix: string, level?: number, ...args: string[]): void { console.log(prefix, level, args); }" }
  , { name: "js/fn-empty-body", src: "function noop() {}" }
  , { name: "js/fn-expr", src: "const handler = function onEvent(e: Event) { return e.type; };" }
  -- Arrow Functions (8)
  , { name: "js/arrow-single-param", src: "const inc = x => x + 1;" }
  , { name: "js/arrow-typed-params", src: "const add = (a: number, b: number): number => a + b;" }
  , { name: "js/arrow-obj-return", src: "const make = (x: number) => ({ value: x, doubled: x * 2 });" }
  , { name: "js/arrow-block-body", src: "const run = (a: number, b: number) => { const sum = a + b; return sum * 2; };" }
  , { name: "js/arrow-ternary-body", src: "export const fn = (x: number, y: string): boolean => x > 0 ? true : false;" }
  , { name: "js/arrow-async", src: "const load = async (id: string) => await fetchById(id);" }
  , { name: "js/arrow-nested-curried", src: "const curry = (a: number) => (b: number) => a + b;" }
  , { name: "js/arrow-no-params", src: "const now = () => Date.now();" }
  -- Objects (8)
  , { name: "js/obj-empty", src: "const empty = {};" }
  , { name: "js/obj-singleline", src: "const a = { x: 1 };" }
  , { name: "js/obj-multiline-preserve", src: "const a = {\n  x: 1\n};" }
  , { name: "js/obj-flat-nested", src: "const obj = {a: 1, b: 2, c: {d: 3, e: [1, 2, 3]}};" }
  , { name: "js/obj-shorthand-spread-method", src: "const o = { a, b, ...rest, fn(x: number) { return x + 1; } };" }
  , { name: "js/obj-computed-and-string-keys", src: "const m = { \"content-type\": \"json\", [dynamicKey]: 123, 0: \"zero\" };" }
  , { name: "js/obj-async-method", src: "const api = { async get(id: number) { return await fetch(id); } };" }
  , { name: "js/obj-many-keys", src: "const config = { host: \"localhost\", port: 8080, secure: true, timeout: 5000, retries: 3 };" }
  -- Arrays (6)
  , { name: "js/arr-empty", src: "const xs = [];" }
  , { name: "js/arr-concise-numbers", src: "const x = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10];" }
  , { name: "js/arr-strings", src: "const names = [\"alice\", \"bob\", \"charlie\", \"diana\", \"edward\"];" }
  , { name: "js/arr-nested-matrix", src: "const mat = [[1, 2], [3, 4], [5, 6]];" }
  , { name: "js/arr-objects", src: "const rows = [{ id: 1, name: \"a\" }, { id: 2, name: \"b\" }];" }
  , { name: "js/arr-spread", src: "const merged = [...first, middle, ...second];" }
  -- Method Chains & Calls (8)
  , { name: "js/chain-3-complex", src: "const res = items.filter((x) => x > 0).map((x) => x * 2).reduce((a, b) => a + b, 0);" }
  , { name: "js/chain-2-complex", src: "a.b((x) => x).c((y) => y);" }
  , { name: "js/chain-3-simple", src: "a.b(1).c(2).d(3);" }
  , { name: "js/chain-4-pipeline", src: "const out = records.filter((r) => r.ok).map((r) => r.value).slice(0, 10).join(\", \");" }
  , { name: "js/chain-optional", src: "const val = user?.profile?.getName?.() ?? \"anon\";" }
  , { name: "js/call-hug-object", src: "const x = f({ a: 1, b: 2 });" }
  , { name: "js/call-hug-array", src: "const x = f([1, 2, 3]);" }
  , { name: "js/call-generic-and-new", src: "const map = new Map<string, number>();\nconst v = parse<User>(raw);" }
  -- Ternaries (5)
  , { name: "js/ternary-simple", src: "const y = ok ? 1 : 0;" }
  , { name: "js/ternary-nested-both", src: "const x = a ? b ? c : d : e ? f : g;" }
  , { name: "js/ternary-chained-alt", src: "const grade = score >= 90 ? \"A\" : score >= 80 ? \"B\" : score >= 70 ? \"C\" : \"F\";" }
  , { name: "js/ternary-long-branches", src: "const msg = isAuthenticated ? \"Welcome back to the dashboard\" : \"Please sign in to continue\";" }
  , { name: "js/ternary-in-return", src: "function pick(flag: boolean, a: number, b: number) { return flag ? a + 1 : b - 1; }" }
  -- Binary, Logical & Precedence (6)
  , { name: "js/logical-chain", src: "const x = a && b && c && d && e && f;" }
  , { name: "js/logical-mixed-prec", src: "const ok = (a || b) && (c || d) && !e;" }
  , { name: "js/binary-prec", src: "const x = a + b * c - d / e;" }
  , { name: "js/binary-right-sensitive", src: "const x = a - (b + c) + d / (e * f);" }
  , { name: "js/binary-nullish-and-as", src: "const port = (env.PORT as number) ?? 8080;" }
  , { name: "js/binary-bitwise-and-exp", src: "const mask = ((a << 4) | (b & 0xff)) + c ** 2;" }
  -- Control Flow (7)
  , { name: "js/if-elseif-else", src: "function foo(a: number, b: number) { if (a > b) { return a; } else if (a < b) { return b; } else { return 0; } }" }
  , { name: "js/for-classic", src: "for (let i = 0; i < n; i++) { sum += i; }" }
  , { name: "js/for-of", src: "for (const item of items) { total += item.value; }" }
  , { name: "js/for-in", src: "for (const key in record) { keys.push(key); }" }
  , { name: "js/while-loop", src: "while (x > 0) { x = x - 1; }" }
  , { name: "js/switch-cases", src: "switch (x) { case 1: return \"a\"; case 2: return \"b\"; default: return \"c\"; }" }
  , { name: "js/try-catch-finally", src: "try { foo(); } catch (e) { bar(e); } finally { baz(); }" }
  -- Classes & TypeScript Types (6)
  , { name: "js/class-full", src: "class Point { x: number; y: number; constructor(x: number, y: number) { this.x = x; this.y = y; } dist(): number { return this.x + this.y; } }" }
  , { name: "js/class-extends-static", src: "class Service extends Base { static count = 0; readonly name: string; async start(): Promise<void> { return; } }" }
  , { name: "js/ts-interface", src: "interface User { id: number; readonly name: string; active?: boolean; }" }
  , { name: "js/ts-type-union", src: "type Result<T, E> = { ok: true; value: T } | { ok: false; error: E };" }
  , { name: "js/ts-type-func-and-tuple", src: "type Handler = (req: Request, res: Response) => Promise<[number, string]>;" }
  , { name: "js/ts-array-union-type", src: "type List = (string | number)[];" }
  -- Strings, Templates, Comments & Blank Lines (8)
  , { name: "js/template-literal", src: "const msg = `hello ${user.name}, count=${items.length}!`;" }
  , { name: "js/quotes-normalize", src: "const s1 = 'hello';\nconst s2 = 'say \"hi\"';" }
  , { name: "js/numbers-normalize", src: "const a = 1.00;\nconst b = 1e+05;\nconst c = 0xff;" }
  , { name: "js/comments-leading-trailing", src: "// leading comment\nconst a = 1; // trailing\n/* block */\nconst b = 2;" }
  , { name: "js/comments-in-object", src: "const cfg = {\n  // host setting\n  host: \"localhost\", // default\n  port: 8080,\n};" }
  , { name: "js/comments-in-function", src: "function run() {\n  // step 1\n  const x = 1;\n\n  // step 2\n  return x + 1; // result\n}" }
  , { name: "js/comments-dangling-empty-block", src: "function todo() {\n  // implement later\n}" }
  , { name: "js/blank-lines-collapse", src: "const a = 1;\n\n\n\nconst b = 2;\nconst c = 3;" }
  -- Empty, Comment-Only, Unicode & Edge Cases (10)
  , { name: "js/empty-input", src: "" }
  , { name: "js/whitespace-only", src: "   \n\t\n  " }
  , { name: "js/comment-line-only", src: "// standalone header comment\n" }
  , { name: "js/comment-block-only", src: "/* standalone block comment */" }
  , { name: "js/comment-multi-standalone", src: "// first\n\n// second\n" }
  , { name: "js/unicode-cjk-string", src: "const msg = \"日本語 テスト café\";" }
  , { name: "js/unicode-emoji-string", src: "const rocket = \"launch 🚀 done ✅\";" }
  , { name: "js/unicode-cjk-array-wrap", src: "const labels = [\"日本語テスト\", \"漢字文字列\", \"カタカナ配列\", \"ひらがな要素\"];" }
  , { name: "js/deep-nested-parens", src: "const x = (((((1 + 2)))));" }
  , { name: "js/empty-statements-stripped", src: ";;;" }
  -- Hardening Regression Suite (27): Precedence, Parens, Templates, Strings/Numbers, Comments, Unicode, Control Flow
  , { name: "js/exp-left-nested", src: "const x = (a ** b) ** c;" }
  , { name: "js/exp-right-nested", src: "const x = a ** (b ** c);" }
  , { name: "js/exp-right-flat", src: "const x = a ** b ** c;" }
  , { name: "js/exp-unary-and-update", src: "const x = (-1) ** 2 + (++a) ** b + (a++) ** c + 2 ** -1;" }
  , { name: "js/exp-await", src: "async function f() { return (await a) ** (await b); }" }
  , { name: "js/eq-and-rel-right-nested", src: "const a1 = a === (b === c);\nconst a2 = (a === b) === c;\nconst a3 = a < (b < c);\nconst a4 = a in (b in c);\nconst a5 = a instanceof (b instanceof c);" }
  , { name: "js/arith-mixed-and-right", src: "const x = a + (b + c) + (d * e) / f + (g / h) * i + (j % k) % l;" }
  , { name: "js/expr-stmt-object-and-member", src: "({ a: 1 });\n({ a: 1 }).a;\n({ a: 1 }) + 1;\n({ a } = obj);" }
  , { name: "js/expr-stmt-iife-and-rhs", src: "(function () { return 1; })();\n(function () {}).call(x);\nconst r = (function () { return 1; })();" }
  , { name: "js/arrow-object-leftmost", src: "const f = (x: number) => ({ a: x }).a;\nconst g = (x: number) => ({ a: x }) + 1;\nconst h = (x: number) => ({ a: x }) ? 1 : 2;" }
  , { name: "js/number-member-parens", src: "const s1 = (1).toString();\nconst s2 = (1.5).toString();\nconst s3 = (1)?.toString();\nconst s4 = (1).toString().trim().toUpperCase();" }
  , { name: "js/template-multiline-col-reset", src: "const s = `line1\n  line2\n${a + b}`;" }
  , { name: "js/template-multiline-in-fn", src: "function f() {\n  const s = `line1\n  line2\n${a + b}`;\n}" }
  , { name: "js/quotes-escaped-minimize", src: "const s1 = \"say \\\"hi\\\"\";\nconst s2 = 'a\"b\\'c';\nconst s3 = \"a\\\"b\\\"c'd\";\nconst s4 = \"a\\\\\\\"b\";" }
  , { name: "js/numbers-edge-formats", src: "const a = .5;\nconst b = 1.;\nconst c = 0XFF;\nconst d = 0B10;\nconst e = 0O77;\nconst f = 1_000_000;\nconst g = 1_000.50;\nconst h = 1_000.50_0;" }
  , { name: "js/comments-array-leading", src: "const xs = [\n  // item 1\n  1,\n  // item 2\n  2,\n];" }
  , { name: "js/comments-array-trailing-blank", src: "const xs = [\n  1, // one\n\n  2, // two\n];" }
  , { name: "js/comments-array-inline-block", src: "const xs = [/* a */ 1, /* b */ 2];\nconst ys = [1, /* mid */ 2];" }
  , { name: "js/comments-mid-expr", src: "const a = /* mid */ 1;\nconst b = 1 + /* mid */ 2;\nconst c = 1 /* mid */ + 2;\nconst d = /* c1 */ foo(/* c2 */ 1, /* c3 */ 2);" }
  , { name: "js/unicode-identifiers", src: "const café = 1;\nconst naïve = 2;\nconst 日本語 = café + naïve;\nconst $αβγ = 日本語;" }
  , { name: "js/unicode-cjk-straddle-40", src: "const msg = [\"日本語テスト\", \"漢字文字\", \"カナ\"];" }
  , { name: "js/unicode-emoji-zwj-straddle-40", src: "const em = [\"👨‍👩‍👧‍👦\", \"👍🏽\", \"❤️\", \"🚀\", \"ok\"];" }
  , { name: "js/braceless-if-else", src: "if (a) foo(); else bar();\nif (a) foo(); else if (b) bar(); else baz();\nif (a) { foo(); } else bar();" }
  , { name: "js/empty-switch-and-loops", src: "switch (x) {}\nif (a);\nwhile (a);\nfor (;;);" }
  , { name: "js/generic-arrow-params", src: "const f = <T>(x: T) => x;\nconst g = <T, U>(x: T, y: U) => x;\nconst h = <T extends number>(x: T) => x;\nconst k = <T = number>(x: T) => x;" }
  , { name: "js/comment-with-empty-semis", src: "// hi\n;;;" }
  , { name: "js/block-comment-with-empty-semis", src: "function f() { // hi\n;;; }" }
  ]

invalidJsCases :: Array NamedInput
invalidJsCases =
  [ { name: "js-err/unterminated-str", src: "const s = \"hello;" }
  , { name: "js-err/unterminated-block-comment", src: "/* unclosed" }
  , { name: "js-err/unterminated-template", src: "const t = `abc ${x;" }
  , { name: "js-err/missing-rparen", src: "function f(a, b { return a; }" }
  , { name: "js-err/unexpected-token", src: "const = 1;" }
  , { name: "js-err/missing-obj-comma", src: "const o = { a: 1 b: 2 };" }
  , { name: "js-err/missing-obj-comma-newline", src: "const o = { a: 1\nb: 2 };" }
  , { name: "js-err/missing-semi-same-line", src: "const x = 1 2;" }
  , { name: "js-err/missing-semi-after-block-cmt", src: "const x = 1 /* c */ 2;" }
  , { name: "js-err/unary-base-exp", src: "const x = -1 ** 2;" }
  , { name: "js-err/if-missing-semi-before-else", src: "if (a) foo() else bar();" }
  , { name: "js-err/missing-interface-sep", src: "interface Foo { a: number b: string }" }
  ]

-- =============================================================================
-- Suite 4: Deep Nesting & Iterative Stack-Safety Stress Tests
-- =============================================================================

runDeepStressTests :: Array { name :: String, ok :: Boolean, detail :: String }
runDeepStressTests =
  [ let
      d = buildNestedGroups 1000 false
      out = printDocToString (opts 80) d
    in
      { name: "stress/1000-deep-group-indent-flat", ok: out == "leaf", detail: "got=" <> out }
  , let
      d = buildNestedGroups 2000 false
      out = printDocToString (opts 80) d
    in
      { name: "stress/2000-deep-group-indent-flat", ok: out == "leaf", detail: "got=" <> out }
  , let
      d = buildNestedGroups 600 true
      out = printDocToString (opts 80) d
      expectedLen = 1 + 1200 + 4
      ok = willBreak d && CU.length out == expectedLen && CU.take 1 out == "\n" && CU.drop (expectedLen - 4) out == "leaf"
    in
      { name: "stress/600-deep-group-indent-broken", ok, detail: "len=" <> show (CU.length out) <> " expected=" <> show expectedLen }
  , let
      d = buildWideFill 1200
      out = printDocToString (opts 60) d
      lines = SC.split (Pattern "\n") out
      maxLineLen = Array.foldl (\acc l -> max acc (CU.length l)) 0 lines
      ok = Array.length lines > 10 && maxLineLen <= 60 && CU.take 4 out == "0, 1" && CU.drop (CU.length out - 4) out == "1199"
    in
      { name: "stress/1200-item-fill", ok, detail: "lines=" <> show (Array.length lines) <> " maxLineLen=" <> show maxLineLen }
  , let
      d = buildWideConcat 2000
      out = printDocToString (opts 80) d
      -- Lengths of "0".."1999": 10*1 + 90*2 + 900*3 + 1000*4 = 6890
      ok = CU.length out == 6890 && CU.take 5 out == "01234" && CU.drop 6886 out == "1999"
    in
      { name: "stress/2000-item-concat", ok, detail: "len=" <> show (CU.length out) }
  , let
      deepJson = buildDeepJsonArray 500
      ok = case parseJson deepJson, formatJsonWith (opts 80) deepJson of
        Right ast1, Right formatted ->
          case parseJson formatted, formatJsonWith (opts 80) formatted of
            Right ast2, Right formatted2 -> ast1 == ast2 && formatted == formatted2 && CU.length formatted > 1000
            _, _ -> false
        _, _ -> false
    in
      { name: "stress/500-deep-json-array-roundtrip", ok, detail: "deep json array roundtrip failed" }
  , let
      deepObj = buildDeepJsonObject 500
      ok = case parseJson deepObj, formatJsonWith (opts 80) deepObj of
        Right ast1, Right formatted ->
          case parseJson formatted, formatJsonWith (opts 80) formatted of
            Right ast2, Right formatted2 -> ast1 == ast2 && formatted == formatted2 && CU.length formatted > 2000
            _, _ -> false
        _, _ -> false
    in
      { name: "stress/500-deep-json-object-roundtrip", ok, detail: "deep json object roundtrip failed" }
  ]

buildNestedGroups :: Int -> Boolean -> Doc
buildNestedGroups depth withBreak = ST.run do
  docRef <- STRef.new (if withBreak then concat [ hardline, text "leaf" ] else text "leaf")
  ST.for 0 depth \_ -> do
    cur <- STRef.read docRef
    _ <- STRef.write (group (indent cur)) docRef
    pure unit
  STRef.read docRef

buildWideFill :: Int -> Doc
buildWideFill n = fill $ ST.run do
  arr <- STArray.new
  ST.for 0 n \i -> do
    if i < n - 1 then do
      _ <- STArray.push (text (show i <> ",")) arr
      _ <- STArray.push line arr
      pure unit
    else do
      _ <- STArray.push (text (show i)) arr
      pure unit
  STArray.unsafeFreeze arr

buildWideConcat :: Int -> Doc
buildWideConcat n = concat $ ST.run do
  arr <- STArray.new
  ST.for 0 n \i -> do
    _ <- STArray.push (text (show i)) arr
    pure unit
  STArray.unsafeFreeze arr

buildDeepJsonArray :: Int -> String
buildDeepJsonArray depth = ST.run do
  open <- STArray.new
  close <- STArray.new
  ST.for 0 depth \_ -> do
    _ <- STArray.push "[" open
    _ <- STArray.push "]" close
    pure unit
  o <- STArray.unsafeFreeze open
  c <- STArray.unsafeFreeze close
  pure (SC.joinWith "" o <> "1" <> SC.joinWith "" c)

buildDeepJsonObject :: Int -> String
buildDeepJsonObject depth = ST.run do
  open <- STArray.new
  close <- STArray.new
  ST.for 0 depth \_ -> do
    _ <- STArray.push "{\"a\":" open
    _ <- STArray.push "}" close
    pure unit
  o <- STArray.unsafeFreeze open
  c <- STArray.unsafeFreeze close
  pure (SC.joinWith "" o <> "1" <> SC.joinWith "" c)

-- =============================================================================
-- Suite 5: Doc Utils & Width Unit Checks
-- =============================================================================

runDocUtilsChecks :: Array { name :: String, ok :: Boolean, detail :: String }
runDocUtilsChecks =
  [ { name: "utils/willBreak-hardline"
    , ok: willBreak (group (concat [ text "a", hardline, text "b" ]))
    , detail: "expected true"
    }
  , { name: "utils/willBreak-softline-false"
    , ok: not (willBreak (group (concat [ text "a", softline, text "b" ])))
    , detail: "expected false"
    }
  , { name: "utils/willBreak-condGroup-flat0-false"
    , ok: not (willBreak (conditionalGroup [ text "flat", hardline ]))
    , detail: "expected false"
    }
  , { name: "utils/canBreak-line-true"
    , ok: canBreak (concat [ text "a", line, text "b" ])
    , detail: "expected true"
    }
  , { name: "utils/canBreak-text-false"
    , ok: not (canBreak (text "abc"))
    , detail: "expected false"
    }
  , { name: "utils/removeLines"
    , ok: printDocToString (opts 4) (removeLines (group (concat [ text "a", line, text "b", softline, ifBreak (text "X") (text "Y") ]))) == "a bY"
    , detail: "removeLines mismatch"
    }
  , { name: "utils/stripTrailingHardline"
    , ok: printDocToString (opts 80) (stripTrailingHardline (concat [ text "a", hardline, text "b", hardline, hardline ])) == "a\nb"
    , detail: "stripTrailingHardline mismatch"
    }
  , { name: "utils/stripTrailingHardline-bare"
    , ok: printDocToString (opts 80) (stripTrailingHardline hardline) == ""
        && printDocToString (opts 80) (stripTrailingHardline literalline) == ""
    , detail: "stripTrailingHardline on bare hardline/literalline should be empty"
    }
  , { name: "utils/replaceEndOfLine"
    , ok: printDocToString (opts 80) (indent (replaceEndOfLine hardline (text "a\nb\nc"))) == "a\n  b\n  c"
    , detail: "replaceEndOfLine mismatch"
    }
  , { name: "width/ascii"
    , ok: getStringWidth "hello world" == 11
    , detail: "expected 11"
    }
  , { name: "width/cjk-wide"
    , ok: getStringWidth "日本語" == 6
    , detail: "expected 6"
    }
  , { name: "width/combining-zero"
    , ok: getStringWidth "e\x0301" == 1
    , detail: "expected 1"
    }
  , { name: "width/emoji-wide"
    , ok: getStringWidth "🚀" == 2 && getStringWidth "日本語😀" == 8
    , detail: "expected 2 and 8"
    }
  , { name: "width/emoji-grapheme-clusters"
    , ok: getStringWidth "👨‍👩‍👧‍👦" == 2
        && getStringWidth "👍🏽" == 2
        && getStringWidth "🇺🇸" == 2
        && getStringWidth "❤️" == 2
        && getStringWidth "❤\xFE0E" == 1
        && getStringWidth "1\xFE0F\x20E3" == 2
        && getStringWidth "👩‍💻" == 2
        && getStringWidth "🏳️‍🌈" == 2
        && getStringWidth "🏴󠁧󠁢󠁥󠁮󠁧󠁿" == 2
    , detail: "emoji cluster widths mismatch Prettier 3.9.4"
    }
  , { name: "width/latin-accented"
    , ok: getStringWidth "café" == 4
    , detail: "expected 4"
    }
  ]

-- =============================================================================
-- Suite 6: Multi-Option Matrix (`useTabs`, `tabWidth: 4`, `EolCRLF`, `printWidth: 0/1`)
-- =============================================================================

runOptionMatrixChecks :: Array { name :: String, ok :: Boolean, detail :: String }
runOptionMatrixChecks =
  let
    oTabs4 = { printWidth: 40, tabWidth: 4, useTabs: true, endOfLine: EolLF }
    oCrlf4 = { printWidth: 40, tabWidth: 4, useTabs: false, endOfLine: EolCRLF }
    oPw0 = { printWidth: 0, tabWidth: 2, useTabs: false, endOfLine: EolLF }
    oPw1 = { printWidth: 1, tabWidth: 2, useTabs: false, endOfLine: EolLF }
    jsonSrc = "{\n  \"a\": [1, 2, 3],\n  \"b\": { \"nested\": true }\n}"
    jsSrc = "function f(a: number, b: number) { return a + b; }"
    checkJson name o exp = case formatJsonWith o jsonSrc of
      Right out1 -> case formatJsonWith o out1 of
        Right out2 -> { name, ok: out1 == exp && out1 == out2, detail: "got=" <> show out1 }
        Left e -> { name, ok: false, detail: "reformat err=" <> e }
      Left e -> { name, ok: false, detail: "err=" <> e }
    checkJs name o exp = case formatJsWith o jsSrc of
      Right out1 -> case formatJsWith o out1 of
        Right out2 -> { name, ok: out1 == exp && out1 == out2, detail: "got=" <> show out1 }
        Left e -> { name, ok: false, detail: "reformat err=" <> e }
      Left e -> { name, ok: false, detail: "err=" <> e }
  in
    [ checkJson "opts/json-useTabs-tw4" oTabs4 "{\n\t\"a\": [1, 2, 3],\n\t\"b\": { \"nested\": true }\n}\n"
    , checkJson "opts/json-crlf-tw4" oCrlf4 "{\r\n    \"a\": [1, 2, 3],\r\n    \"b\": { \"nested\": true }\r\n}\r\n"
    , checkJson "opts/json-pw0" oPw0 "{\n  \"a\": [\n    1,\n    2,\n    3\n  ],\n  \"b\": {\n    \"nested\": true\n  }\n}\n"
    , checkJson "opts/json-pw1" oPw1 "{\n  \"a\": [\n    1,\n    2,\n    3\n  ],\n  \"b\": {\n    \"nested\": true\n  }\n}\n"
    , checkJs "opts/js-useTabs-tw4" oTabs4 "function f(a: number, b: number) {\n\treturn a + b;\n}\n"
    , checkJs "opts/js-crlf-tw4" oCrlf4 "function f(a: number, b: number) {\r\n    return a + b;\r\n}\r\n"
    , checkJs "opts/js-pw0" oPw0 "function f(\n  a: number,\n  b: number,\n) {\n  return (\n    a +\n    b\n  );\n}\n"
    , checkJs "opts/js-pw1" oPw1 "function f(\n  a: number,\n  b: number,\n) {\n  return (\n    a +\n    b\n  );\n}\n"
    ]

-- =============================================================================
-- Runner
-- =============================================================================

printWidths :: Array Int
printWidths = [ 20, 40, 80, 120 ]

runAllTests :: CaseResult
runAllTests = ST.run do
  passRef <- STRef.new 0
  failRef <- STRef.new 0
  fails <- STArray.new
  let
    recordPass = do
      _ <- STRef.modify (_ + 1) passRef
      pure unit
    recordFail msg = do
      _ <- STRef.modify (_ + 1) failRef
      _ <- STArray.push msg fails
      pure unit

  -- 1. Doc IR cases
  ST.for 0 (Array.length docIrCases) \i -> do
    case Array.index docIrCases i of
      Nothing -> pure unit
      Just tc -> do
        let got = printDocToString tc.options tc.doc
        if got == tc.expected then recordPass
        else recordFail ("FAIL [" <> tc.name <> "] expected=" <> show tc.expected <> " got=" <> show got)

  -- 2. Doc utils & width checks
  ST.for 0 (Array.length runDocUtilsChecks) \i -> do
    case Array.index runDocUtilsChecks i of
      Nothing -> pure unit
      Just chk ->
        if chk.ok then recordPass
        else recordFail ("FAIL [" <> chk.name <> "] " <> chk.detail)

  -- 3. Deep nesting stress tests
  ST.for 0 (Array.length runDeepStressTests) \i -> do
    case Array.index runDeepStressTests i of
      Nothing -> pure unit
      Just chk ->
        if chk.ok then recordPass
        else recordFail ("FAIL [" <> chk.name <> "] " <> chk.detail)

  -- 4. JSON conformance: format + idempotency + AST semantic preservation across 4 printWidths
  ST.for 0 (Array.length jsonCases) \i -> do
    case Array.index jsonCases i of
      Nothing -> pure unit
      Just tc -> do
        let origAst = parseJson tc.src
        ST.for 0 (Array.length printWidths) \wi -> do
          case Array.index printWidths wi of
            Nothing -> pure unit
            Just pw -> do
              let o = opts pw
              case formatJsonWith o tc.src of
                Left err ->
                  recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] format err: " <> err)
                Right out1 -> do
                  -- Idempotency check
                  case formatJsonWith o out1 of
                    Left err2 ->
                      recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] reformat err: " <> err2)
                    Right out2 ->
                      if out1 /= out2 then
                        recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] non-idempotent")
                      else
                        -- AST semantic preservation check
                        case origAst, parseJson out1 of
                          Right a1, Right a2 ->
                            if a1 == a2 then recordPass
                            else recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] JSON AST semantic drift")
                          _, _ ->
                            recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] JSON reparse failed")

  -- 5. Invalid JSON rejection checks
  ST.for 0 (Array.length invalidJsonCases) \i -> do
    case Array.index invalidJsonCases i of
      Nothing -> pure unit
      Just tc -> case parseJson tc.src of
        Left _ -> recordPass
        Right _ -> recordFail ("FAIL [" <> tc.name <> "] expected JSON parse error")

  -- 6. JS/TS conformance: format + idempotency + AST semantic preservation across 4 printWidths
  ST.for 0 (Array.length jsCases) \i -> do
    case Array.index jsCases i of
      Nothing -> pure unit
      Just tc -> do
        let origAst = map normalizeProgramForEq (parseJs tc.src)
        ST.for 0 (Array.length printWidths) \wi -> do
          case Array.index printWidths wi of
            Nothing -> pure unit
            Just pw -> do
              let o = opts pw
              case formatJsWith o tc.src of
                Left err ->
                  recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] format err: " <> err)
                Right out1 -> do
                  -- Idempotency check
                  case formatJsWith o out1 of
                    Left err2 ->
                      recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] reformat err: " <> err2)
                    Right out2 ->
                      if out1 /= out2 then
                        recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] non-idempotent")
                      else
                        -- AST semantic preservation check
                        case origAst, map normalizeProgramForEq (parseJs out1) of
                          Right a1, Right a2 ->
                            if a1 == a2 then recordPass
                            else recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] JS/TS AST semantic drift")
                          _, _ ->
                            recordFail ("FAIL [" <> tc.name <> " pw=" <> show pw <> "] JS/TS reparse failed")

  -- 7. Invalid JS/TS rejection checks
  ST.for 0 (Array.length invalidJsCases) \i -> do
    case Array.index invalidJsCases i of
      Nothing -> pure unit
      Just tc -> case parseJs tc.src of
        Left _ -> recordPass
        Right _ -> recordFail ("FAIL [" <> tc.name <> "] expected JS/TS parse error")

  -- 8. Multi-option matrix (`useTabs`, `tabWidth: 4`, `EolCRLF`, `printWidth: 0/1`)
  ST.for 0 (Array.length runOptionMatrixChecks) \i -> do
    case Array.index runOptionMatrixChecks i of
      Nothing -> pure unit
      Just chk ->
        if chk.ok then recordPass
        else recordFail ("FAIL [" <> chk.name <> "] " <> chk.detail)

  passed <- STRef.read passRef
  failed <- STRef.read failRef
  failures <- STArray.unsafeFreeze fails
  pure { passed, failed, failures }

main :: Effect Unit
main = do
  let res = runAllTests
  log ("PURS_PRETTIER_TEST_SUMMARY passed=" <> show res.passed <> " failed=" <> show res.failed <> " total=" <> show (res.passed + res.failed))
  if res.failed == 0 then
    log "PURS_PRETTIER_TEST_STATUS=PASS"
  else do
    log "PURS_PRETTIER_TEST_STATUS=FAIL"
    let n = Array.length res.failures
    printFails 0 n res.failures
    unsafeCrashWith ("purs-prettier test suite failed: " <> show res.failed <> " failure(s)")
  where
  printFails :: Int -> Int -> Array String -> Effect Unit
  printFails i n arr =
    when (i < n && i < 30) do
      case Array.index arr i of
        Just msg -> log msg
        Nothing -> pure unit
      printFails (i + 1) n arr
