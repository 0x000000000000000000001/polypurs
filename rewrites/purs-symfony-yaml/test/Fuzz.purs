module Test.Fuzz
  ( FuzzReport
  , runRoundtripFuzz
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints as CP
import Data.Tuple (Tuple(..))
import Data.Yaml
  ( DumpOptions
  , YamlDate(..)
  , YamlValue(..)
  , deepEq
  , defaultDumpOptions
  , dumpDocuments
  , dumpWith
  , formatError
  , parse
  , parseDocuments
  , toCanonicalJson
  )

type FuzzReport =
  { passed :: Int
  , failed :: Int
  , failures :: Array String
  }

bomPrefix :: String
bomPrefix = CP.singleton (fromMaybe (CP.codePointFromChar ' ') (toEnum 0xFEFF))

-- | Pure deterministic LCG PRNG (strictly within signed 32-bit Int bounds via mod 2147483647).
nextSeed :: Int -> Int
nextSeed s =
  let
    -- Park-Miller minimal standard generator using Schrage's method (zero 32-bit overflow!)
    q = 127773
    r = 2836
    hi = s / q
    lo = s `mod` q
    test = 16807 * lo - r * hi
  in
    if test > 0 then test else test + 2147483647

randRange :: Int -> Int -> { val :: Int, seed :: Int }
randRange s bound =
  let s' = nextSeed s
  in { val: s' `mod` bound, seed: s' }

-- | Run deterministic round-trip fuzzing: `parse(dumpWith opts v) == v`
-- | across 7 DumpOptions profiles (including indent=1 and indent=10) plus multi-document streams.
runRoundtripFuzz :: Int -> FuzzReport
runRoundtripFuzz count =
  let
    profiles :: Array { label :: String, opts :: DumpOptions }
    profiles =
      [ { label: "block-default", opts: defaultDumpOptions }
      , { label: "inline-0", opts: defaultDumpOptions { inlineLevel = 0 } }
      , { label: "inline-2", opts: defaultDumpOptions { inlineLevel = 2 } }
      , { label: "indent-1", opts: defaultDumpOptions { indent = 1 } }
      , { label: "indent-4", opts: defaultDumpOptions { indent = 4 } }
      , { label: "indent-10", opts: defaultDumpOptions { indent = 10 } }
      , { label: "no-literal-blocks", opts: defaultDumpOptions { useLiteralBlocks = false } }
      ]
    singleRes = runSingleLoop 1234567 profiles { passed: 0, failed: 0, failures: [] }
    multiRes = runMultiLoop 7654321 singleRes
  in
    multiRes
  where
  runSingleLoop seed0 profiles acc0 =
    tailRec go { i: 0, seed: seed0, acc: acc0 }
    where
    go { i, seed, acc }
      | i >= count = Done acc
      | otherwise =
          let
            gen = genValue seed 3
            profIdx = i `mod` Array.length profiles
            prof = case Array.index profiles profIdx of
              Just p -> p
              Nothing -> { label: "default", opts: defaultDumpOptions }
            dumped = dumpWith prof.opts gen.val
            acc' = case parse dumped of
              Left err ->
                acc
                  { failed = acc.failed + 1
                  , failures = Array.snoc acc.failures
                      ("fuzz#" <> show i <> " [" <> prof.label <> "] re-parse error: " <> formatError err <> "\n  dumped:\n" <> dumped)
                  }
              Right parsed ->
                if deepEq gen.val parsed then
                  acc { passed = acc.passed + 1 }
                else
                  acc
                    { failed = acc.failed + 1
                    , failures = Array.snoc acc.failures
                        ("fuzz#" <> show i <> " [" <> prof.label <> "] mismatch:\n  orig  : " <> toCanonicalJson gen.val <> "\n  parsed: " <> toCanonicalJson parsed <> "\n  dumped:\n" <> dumped)
                    }
          in
            Loop { i: i + 1, seed: gen.seed, acc: acc' }

  runMultiLoop seed0 acc0 =
    tailRec go { i: 0, seed: seed0, acc: acc0 }
    where
    go { i, seed, acc }
      | i >= 20 = Done acc
      | otherwise =
          let
            nRes = randRange seed 4
            docCount = nRes.val + 1
            docsGen = genArray nRes.seed docCount 2
            dumped = dumpDocuments docsGen.vals
            acc' = case parseDocuments dumped of
              Left err ->
                acc
                  { failed = acc.failed + 1
                  , failures = Array.snoc acc.failures
                      ("fuzz-multi#" <> show i <> " re-parse error: " <> formatError err <> "\n  dumped:\n" <> dumped)
                  }
              Right parsedDocs ->
                if docsGen.vals == parsedDocs then
                  acc { passed = acc.passed + 1 }
                else
                  acc
                    { failed = acc.failed + 1
                    , failures = Array.snoc acc.failures
                        ("fuzz-multi#" <> show i <> " mismatch:\n  orig  : " <> show docsGen.vals <> "\n  parsed: " <> show parsedDocs)
                    }
          in
            Loop { i: i + 1, seed: docsGen.seed, acc: acc' }

genValue :: Int -> Int -> { val :: YamlValue, seed :: Int }
genValue seed depth =
  let
    maxTag = if depth <= 0 then 6 else 10
    r = randRange seed maxTag
  in
    case r.val of
      0 -> { val: YNull, seed: r.seed }
      1 ->
        let b = randRange r.seed 2
        in { val: YBool (b.val == 1), seed: b.seed }
      2 -> genInt r.seed
      3 -> genFloat r.seed
      4 -> genString r.seed
      5 -> genDate r.seed
      6 ->
        let
          lenR = randRange r.seed 5
          items = genArray lenR.seed lenR.val (depth - 1)
        in
          { val: YSeq items.vals, seed: items.seed }
      7 ->
        let
          lenR = randRange r.seed 5
          pairs = genMapPairs lenR.seed lenR.val (depth - 1)
        in
          { val: YMap pairs.pairs, seed: pairs.seed }
      8 ->
        -- Explicitly stress YTagged wrapping multiline/leading-space strings
        let
          tagR = randRange r.seed (Array.length sampleTags)
          tag = case Array.index sampleTags tagR.val of
            Just t -> t
            Nothing -> "!custom"
          strGen = genString tagR.seed
        in
          { val: YTagged tag strGen.val, seed: strGen.seed }
      _ ->
        let
          tagR = randRange r.seed (Array.length sampleTags)
          tag = case Array.index sampleTags tagR.val of
            Just t -> t
            Nothing -> "!custom"
          -- YAML 1.2 allows at most one tag per node, so generate a non-tagged inner value
          inner = genUntaggedValue tagR.seed (depth - 1)
        in
          { val: YTagged tag inner.val, seed: inner.seed }

genUntaggedValue :: Int -> Int -> { val :: YamlValue, seed :: Int }
genUntaggedValue seed depth =
  let
    maxTag = if depth <= 0 then 6 else 8
    r = randRange seed maxTag
  in
    case r.val of
      0 -> { val: YNull, seed: r.seed }
      1 ->
        let b = randRange r.seed 2
        in { val: YBool (b.val == 1), seed: b.seed }
      2 -> genInt r.seed
      3 -> genFloat r.seed
      4 -> genString r.seed
      5 -> genDate r.seed
      6 ->
        let
          lenR = randRange r.seed 5
          items = genArray lenR.seed lenR.val (depth - 1)
        in
          { val: YSeq items.vals, seed: items.seed }
      _ ->
        let
          lenR = randRange r.seed 5
          pairs = genMapPairs lenR.seed lenR.val (depth - 1)
        in
          { val: YMap pairs.pairs, seed: pairs.seed }

genInt :: Int -> { val :: YamlValue, seed :: Int }
genInt seed =
  let r = randRange seed 7
  in case r.val of
    0 -> { val: YInt 0, seed: r.seed }
    1 -> { val: YInt (-1), seed: r.seed }
    2 -> { val: YInt 2147483647, seed: r.seed }
    3 -> { val: YInt (-2147483648), seed: r.seed }
    _ ->
      let
        mag = randRange r.seed 100000
        sgn = randRange mag.seed 2
        v = if sgn.val == 0 then mag.val else negate mag.val
      in
        { val: YInt v, seed: sgn.seed }

genFloat :: Int -> { val :: YamlValue, seed :: Int }
genFloat seed =
  let r = randRange seed 8
  in case r.val of
    0 -> { val: YFloat 0.0, seed: r.seed }
    1 -> { val: YFloat (negate 0.0), seed: r.seed }
    2 -> { val: YFloat Number.infinity, seed: r.seed }
    3 -> { val: YFloat (negate Number.infinity), seed: r.seed }
    4 -> { val: YFloat Number.nan, seed: r.seed }
    5 -> { val: YFloat 42.0, seed: r.seed }
    _ ->
      let
        num = randRange r.seed 10000
        sgn = randRange num.seed 2
        -- Exact binary fraction (divide by 8) to avoid cross-runtime decimal rounding noise
        f = Int.toNumber num.val / 8.0
        v = if sgn.val == 0 then f else negate f
      in
        { val: YFloat v, seed: sgn.seed }

genString :: Int -> { val :: YamlValue, seed :: Int }
genString seed =
  let
    r = randRange seed (Array.length trickyStrings)
    s = case Array.index trickyStrings r.val of
      Just x -> x
      Nothing -> "fallback"
  in
    { val: YString s, seed: r.seed }

genDate :: Int -> { val :: YamlValue, seed :: Int }
genDate seed =
  let
    yR = randRange seed 40
    mR = randRange yR.seed 12
    dR = randRange mR.seed 28
    tR = randRange dR.seed 3
    year = 1995 + yR.val
    month = 1 + mR.val
    day = 1 + dR.val
  in
    case tR.val of
      0 ->
        { val: YDate (YamlDate { year, month, day, hasTime: false, hour: 0, minute: 0, second: 0, fraction: "", tzOffset: Nothing })
        , seed: tR.seed
        }
      1 ->
        let
          hR = randRange tR.seed 24
          miR = randRange hR.seed 60
          sR = randRange miR.seed 60
        in
          { val: YDate (YamlDate { year, month, day, hasTime: true, hour: hR.val, minute: miR.val, second: sR.val, fraction: "", tzOffset: Just 0 })
          , seed: sR.seed
          }
      _ ->
        let
          hR = randRange tR.seed 24
          miR = randRange hR.seed 60
          sR = randRange miR.seed 60
          tzR = randRange sR.seed 5
          tz = case tzR.val of
            0 -> Nothing
            1 -> Just 0
            2 -> Just (-300)
            3 -> Just 120
            _ -> Just 330
        in
          { val: YDate (YamlDate { year, month, day, hasTime: true, hour: hR.val, minute: miR.val, second: sR.val, fraction: "25", tzOffset: tz })
          , seed: tzR.seed
          }

genArray :: Int -> Int -> Int -> { vals :: Array YamlValue, seed :: Int }
genArray seed0 count depth = tailRec go { i: 0, s: seed0, acc: [] }
  where
  go { i, s, acc }
    | i >= count = Done { vals: acc, seed: s }
    | otherwise =
        let item = genValue s depth
        in Loop { i: i + 1, s: item.seed, acc: Array.snoc acc item.val }

genMapPairs :: Int -> Int -> Int -> { pairs :: Array (Tuple YamlValue YamlValue), seed :: Int }
genMapPairs seed0 count depth = tailRec go { i: 0, s: seed0, acc: [] }
  where
  go { i, s, acc }
    | i >= count = Done { pairs: acc, seed: s }
    | otherwise =
        let
          keyKind = randRange s 10
          kGen =
            if keyKind.val < 7 then
              -- Distinct string key (possibly tricky)
              let
                trickyR = randRange keyKind.seed (Array.length trickyKeys)
                baseK = case Array.index trickyKeys trickyR.val of
                  Just k -> k
                  Nothing -> "k"
              in
                { val: YString (baseK <> "_" <> show i), seed: trickyR.seed }
            else if keyKind.val == 7 then
              { val: YString "<<", seed: keyKind.seed }
            else if keyKind.val == 8 then
              { val: YInt (i + 100), seed: keyKind.seed }
            else
              -- Complex sequence key
              { val: YSeq [ YString ("ck_" <> show i), YInt i ], seed: keyKind.seed }
          vGen = genValue kGen.seed depth
        in
          if hasKey kGen.val acc then
            Loop { i: i + 1, s: vGen.seed, acc }
          else
            Loop { i: i + 1, s: vGen.seed, acc: Array.snoc acc (Tuple kGen.val vGen.val) }

hasKey :: YamlValue -> Array (Tuple YamlValue YamlValue) -> Boolean
hasKey k xs = tailRec go 0
  where
  len = Array.length xs
  go i
    | i >= len = Done false
    | otherwise = case Array.index xs i of
        Just (Tuple k0 _) -> if deepEq k k0 then Done true else Loop (i + 1)
        Nothing -> Done false

sampleTags :: Array String
sampleTags =
  [ "!custom"
  , "!service"
  , "!php/const"
  , "tag:example.com,2026:widget"
  ]

trickyKeys :: Array String
trickyKeys =
  [ "normal"
  , "with: colon"
  , "with #hash"
  , "-dash"
  , "... foo"
  , "--- key"
  , bomPrefix <> "bomkey"
  , " leading"
  , "true"
  , "123"
  , "quote\"key"
  , "café"
  , "line\nbreak"
  ]

trickyStrings :: Array String
trickyStrings =
  [ ""
  , "simple"
  , "hello world"
  , "true"
  , "false"
  , "null"
  , "~"
  , "yes"
  , "no"
  , "123"
  , "-42"
  , "0x1a"
  , "0o77"
  , "3.14"
  , ".inf"
  , "-.inf"
  , ".nan"
  , "2026-12-25"
  , "<<"
  , "---"
  , "--- foo"
  , "..."
  , "... world"
  , "...\tbar"
  , bomPrefix <> "hello"
  , "a\n" <> bomPrefix <> "b\n"
  , " leading space"
  , "trailing space "
  , "colon: space"
  , "hash # comment"
  , "foo#bar"
  , "http://example.com:8080/a:b"
  , "[flow, brackets]"
  , "{a: 1}"
  , "'single' and \"double\" quotes"
  , "back\\slash\\nliteral"
  , "tab\there"
  , "multi\nline\nclip\n"
  , "multi\nline\nstrip"
  , "  leading indent\nline two\n"
  , "  lead\nline2\n"
  , "   \nline2\n"
  , "\nleading blank line\ntext"
  , "two trailing\n\n"
  , "\n"
  , "a\r\nb"
  , "a\rb\nc"
  , "ctrl\x0000\x0007\x001B\x0085\x00A0"
  , "unicode café 日本語 \x1F680"
  ]
