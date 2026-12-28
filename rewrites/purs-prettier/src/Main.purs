module Main
  ( main
  , genJsonWorkload
  , genJsWorkload
  , buildDocStress
  , checksumSummary
  , fnv1a32
  ) where

import Prelude hiding (join)

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.^.), shl, zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.String.Common as SC
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Console (log)
import Prettier.Doc (Doc, EndOfLine(..), PrintOptions, align, concat, conditionalGroup, dedent, fill, group, hardline, ifBreak, indent, line, lineSuffix, printDocToString, softline, text)
import Prettier.Js (formatJsWith)
import Prettier.Json (formatJsonWith)

-- | Deterministic 32-bit FNV-1a hash over UTF-16 code units, using pure 32-bit
-- | integer ops that avoid JS float precision loss and match across all 6 backends.
fnv1a32 :: String -> Int
fnv1a32 s = ST.run do
  let len = CU.length s
  hRef <- STRef.new (-2128831035) -- 0x811c9dc5 signed 32-bit
  ST.for 0 len \i -> do
    case CU.charAt i s of
      Just ch -> do
        h0 <- STRef.read hRef
        let h1 = h0 .^. (toCharCode ch .&. 0xFF)
        -- 32-bit multiply by 16777619 = (h << 24) + (h << 8) + (h << 7) + (h << 4) + (h << 1) + h
        let h2 = mul32 h1 16777619
        _ <- STRef.write h2 hRef
        pure unit
      Nothing -> pure unit
  STRef.read hRef

-- | Exact 32-bit wrapping multiplication matching `Math.imul` across all backends
-- | (JS, Go, Rust, PHP, Python) without overflowing 53-bit float mantissa.
mul32 :: Int -> Int -> Int
mul32 a b =
  let
    aLo = a .&. 0xFFFF
    aHi = (a `zshr` 16) .&. 0xFFFF
    bLo = b .&. 0xFFFF
    bHi = (b `zshr` 16) .&. 0xFFFF
    lo = aLo * bLo
    mid = ((aHi * bLo + aLo * bHi) .&. 0xFFFF) `shl` 16
  in
    (lo + mid) .&. (-1)

toHex8 :: Int -> String
toHex8 n = ST.run do
  chars <- STArray.new
  ST.for 0 8 \i -> do
    let shift = (7 - i) * 4
    let nibble = (n `zshr` shift) .&. 0xF
    _ <- STArray.push (hexDigit nibble) chars
    pure unit
  frozen <- STArray.unsafeFreeze chars
  pure (SC.joinWith "" frozen)

hexDigit :: Int -> String
hexDigit d = case d of
  0 -> "0"
  1 -> "1"
  2 -> "2"
  3 -> "3"
  4 -> "4"
  5 -> "5"
  6 -> "6"
  7 -> "7"
  8 -> "8"
  9 -> "9"
  10 -> "a"
  11 -> "b"
  12 -> "c"
  13 -> "d"
  14 -> "e"
  _ -> "f"

checksumSummary :: String -> String
checksumSummary out =
  let
    len = CU.length out
    linesCount = Array.length (SC.split (Pattern "\n") out) - 1
    hashHex = toHex8 (fnv1a32 out)
  in
    "len=" <> show len <> " lines=" <> show linesCount <> " fnv=" <> hashHex

-- | Generate a deterministic realistic JSON workload with `n` records containing
-- | nested objects, numeric arrays (exercising `Fill`), string arrays, booleans, and nulls.
genJsonWorkload :: Int -> String
genJsonWorkload n = ST.run do
  items <- STArray.new
  ST.for 0 n \i -> do
    let activeStr = if i `mod` 3 == 0 then "false" else "true"
    let noteStr = if i `mod` 5 == 0 then "null" else "\"record_" <> show i <> "_payload\""
    let score = show (i * 17 `mod` 100) <> "." <> show (i * 7 `mod` 10)
    let nums = "[" <> show i <> "," <> show (i + 1) <> "," <> show (i + 2) <> "," <> show (i + 3) <> "," <> show (i + 4) <> "," <> show (i + 5) <> "," <> show (i + 6) <> "," <> show (i + 7) <> "," <> show (i + 8) <> "," <> show (i + 9) <> "]"
    let tags = "[\"alpha\",\"beta\",\"tier_" <> show (i `mod` 4) <> "\"]"
    let rec = "{\"id\":" <> show i <> ",\"name\":\"user_" <> show i <> "\",\"active\":" <> activeStr <> ",\"score\":" <> score <> ",\"note\":" <> noteStr <> ",\"metrics\":" <> nums <> ",\"tags\":" <> tags <> ",\"nested\":{\"region\":\"eu-" <> show (i `mod` 3) <> "\",\"retries\":" <> show (i `mod` 5) <> "}}"
    _ <- STArray.push rec items
    pure unit
  frozen <- STArray.unsafeFreeze items
  pure ("{\"version\":3,\"count\":" <> show n <> ",\"items\":[" <> SC.joinWith "," frozen <> "]}")

-- | Generate a deterministic realistic TypeScript module workload with `n` sections
-- | exercising imports, interfaces, type unions, arrow functions, method chains,
-- | nested ternaries, objects, numeric arrays, control flow, classes, and comments.
genJsWorkload :: Int -> String
genJsWorkload n = ST.run do
  parts <- STArray.new
  _ <- STArray.push "import { map, filter, reduce, sortBy } from \"./collections\";\nimport type { Result, Config, Metrics } from \"./types\";\n" parts
  ST.for 0 n \i -> do
    let s = show i
    let block =
          "// Section " <> s <> " handler\n"
            <> "export interface Item" <> s <> " { id: number; label: string; active?: boolean; weights: number[]; }\n"
            <> "export type Outcome" <> s <> "<T> = { ok: true; value: T; step: number } | { ok: false; reason: string };\n"
            <> "export const compute" <> s <> " = (items: Item" <> s <> "[], threshold: number, fallback: number): number => {\n"
            <> "  const weights = [1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233]; // fibonacci\n"
            <> "  const summary = items.filter((item) => item.active && item.id > threshold).map((item) => item.id * 2 + weights[0]).reduce((acc, val) => acc + val, fallback);\n"
            <> "  const label = summary > 100 ? summary > 500 ? \"high\" : \"medium\" : threshold > 0 ? \"low\" : \"zero\";\n"
            <> "  const cfg = { id: " <> s <> ", label, active: summary > 0, nested: { retries: 3, timeout: 1500 } };\n"
            <> "  if (cfg.active && summary > fallback) {\n"
            <> "    return summary + cfg.nested.retries * 10;\n"
            <> "  } else if (threshold === 0) {\n"
            <> "    return fallback;\n"
            <> "  } else {\n"
            <> "    return 0;\n"
            <> "  }\n"
            <> "};\n"
    _ <- STArray.push block parts
    pure unit
  frozen <- STArray.unsafeFreeze parts
  pure (SC.joinWith "\n" frozen)

-- | Build a deeply nested Doc IR stress tree (depth `d`, fill width `f`) to
-- | exercise iterative `propagateBreaks`, `fits`, and `printDocToString`.
buildDocStress :: Int -> Int -> Doc
buildDocStress depth fillLen = ST.run do
  let
    fillParts = ST.run do
      arr <- STArray.new
      ST.for 0 fillLen \i -> do
        if i < fillLen - 1 then do
          _ <- STArray.push (text ("item_" <> show i <> ",")) arr
          _ <- STArray.push line arr
          pure unit
        else do
          _ <- STArray.push (text ("item_" <> show i)) arr
          pure unit
      STArray.unsafeFreeze arr
  let
    core = group $ concat
      [ text "root("
      , indent (concat [ softline, fill fillParts, ifBreak (text ",") (text "") ])
      , softline
      , text ")"
      , lineSuffix (text " // end")
      ]
  docRef <- STRef.new core
  ST.for 0 depth \i -> do
    cur <- STRef.read docRef
    let
      probe = text ("probe_" <> show i <> "_0123456789_0123456789_0123456789_0123456789_0123456789_0123456789_0123456789")
      next =
        if i `mod` 7 == 0 then
          -- Put `cur` in a single branch so the doc tree stays strictly O(depth),
          -- exercising ConditionalGroup fallback without 2^(depth/7) DAG duplication.
          conditionalGroup [ probe, indent (concat [ softline, cur ]) ]
        else if i `mod` 5 == 0 then
          group (align 2 (dedent cur))
        else
          group (indent cur)
    _ <- STRef.write next docRef
    pure unit
  finalInner <- STRef.read docRef
  pure (concat [ finalInner, hardline ])

optsOf :: Int -> PrintOptions
optsOf pw = { printWidth: pw, tabWidth: 2, useTabs: false, endOfLine: EolLF }

main :: Effect Unit
main = do
  let jsonSrc = genJsonWorkload 120
  let jsSrc = genJsWorkload 30
  let stressDoc = buildDocStress 600 120

  case formatJsonWith (optsOf 80) jsonSrc of
    Left err -> log ("W1_json_80=ERR:" <> err)
    Right out -> log ("W1_json_80 " <> checksumSummary out)

  case formatJsonWith (optsOf 40) jsonSrc of
    Left err -> log ("W2_json_40=ERR:" <> err)
    Right out -> log ("W2_json_40 " <> checksumSummary out)

  case formatJsWith (optsOf 80) jsSrc of
    Left err -> log ("W3_js_80=ERR:" <> err)
    Right out -> log ("W3_js_80 " <> checksumSummary out)

  case formatJsWith (optsOf 40) jsSrc of
    Left err -> log ("W4_js_40=ERR:" <> err)
    Right out -> log ("W4_js_40 " <> checksumSummary out)

  let stressOut = printDocToString (optsOf 80) stressDoc
  log ("W5_doc_stress " <> checksumSummary stressOut)
