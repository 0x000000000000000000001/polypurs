module Test.Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int (fromString, hexadecimal, rem, toStringAs)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Console (log)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)
import CMark (renderGfmHtml, renderHtml)
import CMark.Scanner (toCodes)
import Test.GfmSpec (gfmCases, runExtraChecks)
import Test.Json (SpecExample, parseSpecJson)

-- Deterministic 31-bit-safe dual checksum over Unicode code points.
-- Stays strictly inside [0, 2^31 - 1] to guarantee bit-exact parity across 32-bit JS
-- and 64-bit Go/Rust/PHP/Python Int representations.
type Checksum = { h1 :: Int, h2 :: Int }

initChecksum :: Checksum
initChecksum = { h1: 1, h2: 0 }

stepChecksum :: Checksum -> Int -> Checksum
stepChecksum acc code =
  let
    c = if code < 0 then 0 else if code < 65521 then code else rem code 65521
    h1' = rem (acc.h1 * 31 + c + 1) 67108859
    h2' = rem (acc.h2 * 131 + c + 7) 16383989
  in
    { h1: h1', h2: h2' }

hashStringWithLen :: Checksum -> String -> { len :: Int, hash :: Checksum }
hashStringWithLen init s =
  let
    codes = toCodes s
    len = Array.length codes
    go i h1 h2
      | i >= len = { len, hash: { h1, h2 } }
      | otherwise =
          let
            code = unsafePartial (Array.unsafeIndex codes i)
            c = if code < 0 then 0 else if code < 65521 then code else rem code 65521
            h1' = rem (h1 * 31 + c + 1) 67108859
            h2' = rem (h2 * 131 + c + 7) 16383989
          in
            go (i + 1) h1' h2'
  in
    go 0 init.h1 init.h2

hashString :: Checksum -> String -> Checksum
hashString init s = (hashStringWithLen init s).hash

formatChecksum :: Checksum -> String
formatChecksum c = toStringAs hexadecimal c.h1 <> "-" <> toStringAs hexadecimal c.h2

findFlagArg :: Array String -> String -> Maybe String
findFlagArg args flag = go 0
  where
  len = Array.length args
  go i
    | i + 1 >= len = Nothing
    | unsafePartial (Array.unsafeIndex args i) == flag = Just (unsafePartial (Array.unsafeIndex args (i + 1)))
    | otherwise = go (i + 1)

hasFlag :: Array String -> String -> Boolean
hasFlag args flag = Array.elem flag args

runSpecCases :: Array SpecExample -> Boolean -> Int -> Maybe Int -> Effect { passed :: Int, total :: Int, hash :: Checksum }
runSpecCases examples verbose limit onlyExample =
  tailRecM step { i: 0, passed: 0, failed: 0, shown: 0, h: initChecksum }
  where
  len = Array.length examples
  step st
    | st.i >= len = pure (Done { passed: st.passed, total: st.passed + st.failed, hash: st.h })
    | otherwise = do
        let ex = unsafePartial (Array.unsafeIndex examples st.i)
        let
          skip = case onlyExample of
            Just target -> ex.example /= target
            Nothing -> false
        if skip then
          pure (Loop (st { i = st.i + 1 }))
        else do
          let actual = renderHtml ex.markdown
          let h' = hashString (stepChecksum st.h ex.example) actual
          if actual == ex.html then
            pure (Loop (st { i = st.i + 1, passed = st.passed + 1, h = h' }))
          else do
            let shouldPrint = verbose && (limit <= 0 || st.shown < limit)
            when shouldPrint do
              log ("FAIL #" <> show ex.example <> " [" <> ex.section <> "]")
              log ("  MD:   " <> show ex.markdown)
              log ("  EXP:  " <> show ex.html)
              log ("  GOT:  " <> show actual)
            pure (Loop (st { i = st.i + 1, failed = st.failed + 1, shown = if shouldPrint then st.shown + 1 else st.shown, h = h' }))

runGfmCases :: Boolean -> Effect { passed :: Int, total :: Int, hash :: Checksum }
runGfmCases verbose =
  tailRecM step { i: 0, passed: 0, failed: 0, h: initChecksum }
  where
  len = Array.length gfmCases
  step st
    | st.i >= len = pure (Done { passed: st.passed, total: len, hash: st.h })
    | otherwise = do
        let tc = unsafePartial (Array.unsafeIndex gfmCases st.i)
        let actual = renderGfmHtml tc.markdown
        let h' = hashString (stepChecksum st.h st.i) actual
        if actual == tc.html then
          pure (Loop (st { i = st.i + 1, passed = st.passed + 1, h = h' }))
        else do
          when verbose do
            log ("GFM FAIL [" <> tc.name <> "]")
            log ("  MD:   " <> show tc.markdown)
            log ("  EXP:  " <> show tc.html)
            log ("  GOT:  " <> show actual)
          pure (Loop (st { i = st.i + 1, failed = st.failed + 1, h = h' }))

runExtraCases :: Boolean -> Effect { passed :: Int, total :: Int, hash :: Checksum }
runExtraCases verbose =
  let
    checks = runExtraChecks unit
    len = Array.length checks
  in
    tailRecM (step checks len) { i: 0, passed: 0, failed: 0, h: initChecksum }
  where
  step checks len st
    | st.i >= len = pure (Done { passed: st.passed, total: len, hash: st.h })
    | otherwise = do
        let tc = unsafePartial (Array.unsafeIndex checks st.i)
        let h' = hashString (stepChecksum st.h st.i) tc.actual
        if tc.actual == tc.expected then
          pure (Loop (st { i = st.i + 1, passed = st.passed + 1, h = h' }))
        else do
          when verbose do
            log ("EXTRA FAIL [" <> tc.name <> "]")
            let expLen = Array.length (toCodes tc.expected)
            let gotLen = Array.length (toCodes tc.actual)
            if expLen < 200 && gotLen < 200 then do
              log ("  EXP:  " <> show tc.expected)
              log ("  GOT:  " <> show tc.actual)
            else do
              log ("  EXP len=" <> show expLen)
              log ("  GOT len=" <> show gotLen)
          pure (Loop (st { i = st.i + 1, failed = st.failed + 1, h = h' }))

runBenchLoop :: Boolean -> String -> Int -> { chars :: Int, hash :: Checksum }
runBenchLoop useGfm input iters = go 0 0 ""
  where
  go i totalChars lastOut
    | i >= iters = { chars: totalChars, hash: hashString initChecksum lastOut }
    | otherwise =
        let
          out = if useGfm then renderGfmHtml input else renderHtml input
        in
          go (i + 1) (totalChars + SCU.length out) out

main :: Effect Unit
main = do
  args <- Process.argv
  let verbose = hasFlag args "--verbose"
  let useGfm = hasFlag args "--gfm-mode"
  let
    limit = case findFlagArg args "--limit" of
      Just s -> case fromString s of
        Just n -> n
        Nothing -> 20
      Nothing -> 20
  let
    onlyExample = case findFlagArg args "--example" of
      Just s -> fromString s
      Nothing -> Nothing

  case findFlagArg args "--render" of
    Just path -> do
      md <- FS.readTextFile UTF8 path
      log (if useGfm then renderGfmHtml md else renderHtml md)
    Nothing -> case findFlagArg args "--bench" of
      Just path -> do
        let
          iters = case findFlagArg args "--iters" of
            Just s -> case fromString s of
              Just n -> n
              Nothing -> 10
            Nothing -> 10
        md <- FS.readTextFile UTF8 path
        let res = runBenchLoop useGfm md iters
        log ("BENCH iters=" <> show iters <> " chars=" <> show res.chars <> " hash=" <> formatChecksum res.hash)
      Nothing -> case findFlagArg args "--parity" of
        Just specPath -> do
          raw <- FS.readTextFile UTF8 specPath
          case parseSpecJson raw of
            Left err -> do
              log ("JSON ERROR: " <> err)
              Process.exit' 1
            Right examples -> do
              sr <- runSpecCases examples false 0 Nothing
              gr <- runGfmCases false
              er <- runExtraCases false
              let h1 = stepChecksum (stepChecksum sr.hash gr.hash.h1) gr.hash.h2
              let combinedHash = stepChecksum (stepChecksum h1 er.hash.h1) er.hash.h2
              log ("PARITY spec=" <> show sr.passed <> "/" <> show sr.total <> " gfm=" <> show gr.passed <> "/" <> show gr.total <> " extra=" <> show er.passed <> "/" <> show er.total <> " hash=" <> formatChecksum combinedHash)
              when (sr.passed /= sr.total || gr.passed /= gr.total || er.passed /= er.total) do
                Process.exit' 1
        Nothing -> case findFlagArg args "--spec" of
          Just specPath -> do
            raw <- FS.readTextFile UTF8 specPath
            case parseSpecJson raw of
              Left err -> do
                log ("JSON ERROR: " <> err)
                Process.exit' 1
              Right examples -> do
                sr <- runSpecCases examples verbose limit onlyExample
                log ("CommonMark 0.31.2 spec: " <> show sr.passed <> "/" <> show sr.total <> " passed (hash=" <> formatChecksum sr.hash <> ")")
                when (sr.passed /= sr.total) do
                  Process.exit' 1
          Nothing -> do
            gr <- runGfmCases true
            log ("GFM suite: " <> show gr.passed <> "/" <> show gr.total <> " passed (hash=" <> formatChecksum gr.hash <> ")")
            er <- runExtraCases true
            log ("API/AST/Stress suite: " <> show er.passed <> "/" <> show er.total <> " passed (hash=" <> formatChecksum er.hash <> ")")
            when (gr.passed /= gr.total || er.passed /= er.total) do
              Process.exit' 1
