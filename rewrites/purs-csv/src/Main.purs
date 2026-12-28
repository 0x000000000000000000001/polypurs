module Main (main) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Csv
  ( QuoteStyle(..)
  , ReaderConfig
  , Trim(..)
  , WriteTerminator(..)
  , byteRecordFieldCount
  , byteRecordFields
  , byteRecordsToStrings
  , defaultReaderConfig
  , defaultWriterConfig
  , digestByteRecords
  , digestByteRecordsContent
  , digestBytesStream
  , fnv1a32Bytes
  , fnv1a32Init
  , fnv1a32Step
  , foldByteChunks
  , foldByteRecordStats
  , foldByteSpanBatchesST
  , hex32
  , parseBytes
  , parseBytesChunked
  , parseBytesViaFold
  , rfc4180ReaderConfig
  , showCsvError
  , writeBytes
  )
import Csv.Suite (generateSyntheticCsvBytes, runFullSuite)
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Char as Char
import Data.Either (Either(..))
import Data.Int as Int
import Data.Int.Bits ((.&.))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String as String
import Data.String.CodeUnits as CU
import Effect (Effect)
import Effect.Console (log)
import Node.Buffer as Buffer
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)

hexNibble :: Int -> String
hexNibble d = case d of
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

escapeJsonString :: String -> String
escapeJsonString s =
  let
    chars = CU.toCharArray s
    n = Array.length chars
    parts = ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        let c = unsafePartial (Array.unsafeIndex chars i)
        let code = Char.toCharCode c
        let piece =
              if code == 0x22 then "\\\""
              else if code == 0x5C then "\\\\"
              else if code == 0x08 then "\\b"
              else if code == 0x0C then "\\f"
              else if code == 0x0A then "\\n"
              else if code == 0x0D then "\\r"
              else if code == 0x09 then "\\t"
              else if code >= 0 && code < 0x20 then
                "\\u00" <> hexNibble (code / 16) <> hexNibble (code `mod` 16)
              else
                CU.singleton c
        _ <- STArray.push piece out
        pure unit
      STArray.unsafeFreeze out
  in
    "\"" <> String.joinWith "" parts <> "\""

renderRowsJson :: Array (Array String) -> String
renderRowsJson rows =
  let
    renderRow row = "[" <> String.joinWith "," (map escapeJsonString row) <> "]"
  in
    "[" <> String.joinWith "," (map renderRow rows) <> "]"

packByteArray :: Array Int -> Array Int
packByteArray raw =
  let
    n = Array.length raw
  in
    if n == 0 then
      []
    else
      ST.run do
        out <- STArray.unsafeThaw (Array.replicate n 0)
        ST.for 0 n \i -> do
          unsafePartial (STArrayP.poke i (unsafePartial (Array.unsafeIndex raw i) .&. 0xFF) out)
        STArray.unsafeFreeze out

readFileBytesSync :: String -> Effect (Array Int)
readFileBytesSync path = do
  buf <- FS.readFile path
  raw <- Buffer.toArray buf
  pure (packByteArray raw)

parseModeConfig :: String -> ReaderConfig
parseModeConfig mode = case mode of
  "strict" -> rfc4180ReaderConfig
  "strict-flex" -> rfc4180ReaderConfig { flexible = true }
  "strict-norm" -> rfc4180ReaderConfig { normalizeQuotedNewlines = true }
  "strict-flex-norm" -> rfc4180ReaderConfig { flexible = true, normalizeQuotedNewlines = true }
  "flex" -> defaultReaderConfig { flexible = true }
  "tsv" -> defaultReaderConfig { delimiter = 9, flexible = true }
  "semi" -> defaultReaderConfig { delimiter = 59, flexible = true }
  "semi-comment" -> defaultReaderConfig { delimiter = 59, comment = Just 35, flexible = true }
  "semi-comment-norm" -> defaultReaderConfig { delimiter = 59, comment = Just 35, flexible = true, normalizeQuotedNewlines = true }
  "trim" -> defaultReaderConfig { trim = TrimAll, flexible = true }
  "comment" -> defaultReaderConfig { comment = Just 35, flexible = true }
  "headers" -> defaultReaderConfig { hasHeaders = true }
  _ -> defaultReaderConfig

runSelftest :: Effect Unit
runSelftest = do
  let res = runFullSuite
  if res.failed > 0 then do
    let
      printFails i =
        if i >= Array.length res.failures then pure unit
        else do
          log ("FAIL: " <> unsafePartial (Array.unsafeIndex res.failures i))
          printFails (i + 1)
    printFails 0
    log ("SELFTEST FAILED: " <> show res.passed <> "/" <> show res.total <> " passed, " <> show res.failed <> " failed")
    Process.exit' 1
  else
    log ("SELFTEST OK: " <> show res.passed <> "/" <> show res.total <> " passed digest=" <> res.digest)

runParseFile :: String -> String -> Effect Unit
runParseFile path mode = do
  bytes <- readFileBytesSync path
  let cfg = parseModeConfig mode
  case parseBytes cfg bytes of
    Left err -> do
      log ("PARSE ERROR: " <> showCsvError err)
      Process.exit' 1
    Right recs -> do
      let totalFields = Array.foldl (\a r -> a + byteRecordFieldCount r) 0 recs
      log
        ( "PARSE OK: file=" <> path
            <> " bytes=" <> show (Array.length bytes)
            <> " rows=" <> show (Array.length recs)
            <> " fields=" <> show totalFields
            <> " digest=" <> digestByteRecords recs
        )

runStreamFile :: String -> Int -> String -> Effect Unit
runStreamFile path chunkSize mode = do
  bytes <- readFileBytesSync path
  let cfg = parseModeConfig mode
  case parseBytes cfg bytes, parseBytesChunked cfg chunkSize bytes of
    Left err, _ -> do
      log ("STREAM BASELINE ERROR: " <> showCsvError err)
      Process.exit' 1
    _, Left err -> do
      log ("STREAM CHUNK ERROR: " <> showCsvError err)
      Process.exit' 1
    Right fullRecs, Right chunkRecs ->
      if fullRecs == chunkRecs then
        log
          ( "STREAM OK: file=" <> path
              <> " chunk=" <> show chunkSize
              <> " rows=" <> show (Array.length chunkRecs)
              <> " digest=" <> digestByteRecords chunkRecs
          )
      else do
        log "STREAM PARITY FAILURE: chunked output diverged from single-shot"
        Process.exit' 1

runRoundtripFile :: String -> String -> Effect Unit
runRoundtripFile path mode = do
  bytes <- readFileBytesSync path
  let rCfg = parseModeConfig mode
  let wCfg = defaultWriterConfig { delimiter = rCfg.delimiter, flexible = rCfg.flexible, terminator = WriteCRLF, quoteStyle = QuoteNecessary }
  case parseBytes rCfg bytes of
    Left err -> do
      log ("RT PARSE1 ERROR: " <> showCsvError err)
      Process.exit' 1
    Right recs1 ->
      let
        rawRows1 = map byteRecordFields recs1
      in
        case writeBytes wCfg rawRows1 of
          Left err -> do
            log ("RT WRITE ERROR: " <> showCsvError err)
            Process.exit' 1
          Right written ->
            case parseBytes rCfg written of
              Left err -> do
                log ("RT PARSE2 ERROR: " <> showCsvError err)
                Process.exit' 1
              Right recs2 ->
                let
                  rawRows2 = map byteRecordFields recs2
                in
                  if rawRows1 == rawRows2 then
                    log
                      ( "ROUNDTRIP OK: file=" <> path
                          <> " rows=" <> show (Array.length recs2)
                          <> " outBytes=" <> show (Array.length written)
                          <> " digest=" <> digestByteRecords recs2
                      )
                  else do
                    log "ROUNDTRIP FAILURE: re-parsed rows differ"
                    Process.exit' 1

runDumpJson :: String -> String -> Effect Unit
runDumpJson path mode = do
  bytes <- readFileBytesSync path
  let cfg = parseModeConfig mode
  case parseBytes cfg bytes of
    Left err -> do
      log ("ERROR: " <> showCsvError err)
      Process.exit' 1
    Right recs ->
      case byteRecordsToStrings recs of
        Left err -> do
          log ("ERROR: " <> showCsvError err)
          Process.exit' 1
        Right rows -> log (renderRowsJson rows)

runStreamStress :: Int -> Int -> Effect Unit
runStreamStress numRows chunkSize = do
  let payload = generateSyntheticCsvBytes numRows
  let cfg = rfc4180ReaderConfig { hasHeaders = true }
  case foldByteChunks cfg chunkSize
    (\acc rec ->
      { rows: acc.rows + 1
      , fields: acc.fields + byteRecordFieldCount rec
      , hash: fnv1a32Step (fnv1a32Bytes acc.hash rec.bytes) (Array.length rec.ends)
      })
    { rows: 0, fields: 0, hash: fnv1a32Init }
    payload of
    Left err -> do
      log ("STRESS ERROR: " <> showCsvError err)
      Process.exit' 1
    Right res ->
      log
        ( "STREAM-STRESS OK: bytes=" <> show (Array.length payload)
            <> " chunk=" <> show chunkSize
            <> " rows=" <> show res.rows
            <> " fields=" <> show res.fields
            <> " digest=" <> hex32 res.hash
        )

runVerifyFold :: String -> String -> Effect Unit
runVerifyFold path mode = do
  bytes <- readFileBytesSync path
  let cfg = parseModeConfig mode
  case parseBytes cfg bytes, parseBytesViaFold cfg bytes, digestBytesStream cfg bytes, foldByteRecordStats cfg bytes of
    Left e1, Left e2, Left e3, Left e4 ->
      if e1 == e2 && e1 == e3 && e1 == e4 then
        log ("VERIFY-FOLD OK (ERROR PARITY): file=" <> path <> " err=" <> showCsvError e1)
      else do
        log ("VERIFY-FOLD ERROR MISMATCH: parse=" <> showCsvError e1 <> " fold=" <> showCsvError e2 <> " stream=" <> showCsvError e3 <> " stats=" <> showCsvError e4)
        Process.exit' 1
    Right r1, Right r2, Right s, Right st ->
      let
        d1 = digestByteRecordsContent r1
        f1 = Array.foldl (\a rec -> a + byteRecordFieldCount rec) 0 r1
        b1 = Array.foldl (\a rec -> a + Array.length rec.bytes) 0 r1
      in
        if r1 == r2 && d1 == s.digest && Array.length r1 == s.rows && f1 == s.fields && b1 == s.bytes && st.rows == s.rows && st.fields == s.fields && st.bytes == s.bytes then
          log
            ( "VERIFY-FOLD OK: file=" <> path
                <> " rows=" <> show s.rows
                <> " fields=" <> show s.fields
                <> " bytes=" <> show s.bytes
                <> " digest=" <> s.digest
            )
        else do
          log
            ( "VERIFY-FOLD MISMATCH: file=" <> path
                <> " eq=" <> show (r1 == r2)
                <> " rows=" <> show (Array.length r1) <> "/" <> show s.rows <> "/" <> show st.rows
                <> " fields=" <> show f1 <> "/" <> show s.fields <> "/" <> show st.fields
                <> " bytes=" <> show b1 <> "/" <> show s.bytes <> "/" <> show st.bytes
                <> " digest=" <> d1 <> "/" <> s.digest
            )
          Process.exit' 1
    _, _, _, _ -> do
      log "VERIFY-FOLD MISMATCH: Ok vs Err diverged"
      Process.exit' 1

runBench :: String -> Int -> Int -> Effect Unit
runBench path chunkSize iters = do
  bytes <- readFileBytesSync path
  let cfg = defaultReaderConfig { flexible = true }
  t0 <- Process.uptime
  let
    loop i accHash accRows accFields accBytes =
      if i >= iters then do
        t1 <- Process.uptime
        let elapsedMs = if t1 > t0 then (t1 - t0) * 1000.0 else 0.0
        if chunkSize <= 0 then
          log
            ( "BENCH OK: file=" <> path
                <> " iters=" <> show iters
                <> " rows=" <> show accRows
                <> " fields=" <> show accFields
                <> " bytes=" <> show accBytes
                <> " digest=" <> hex32 accHash
                <> " total_ms=" <> show elapsedMs
            )
        else
          log ("BENCH OK: file=" <> path <> " iters=" <> show iters <> " rows=" <> show accRows <> " digest=" <> hex32 accHash <> " total_ms=" <> show elapsedMs)
      else if chunkSize <= 0 then
        let
          stepRes = ST.run do
            rowsRef <- STRef.new 0
            fieldsRef <- STRef.new 0
            bytesRef <- STRef.new 0
            res <- foldByteSpanBatchesST cfg bytes \batch -> do
              let rm = batch.rowMeta
              let fl = batch.fieldLens
              let nRows = Array.length rm / 3
              let nFields = Array.length fl
              bSumRef <- STRef.new 0
              ST.for 0 nFields \fi -> do
                bs <- STRef.read bSumRef
                void (STRef.write (bs + unsafePartial (Array.unsafeIndex fl fi)) bSumRef)
              bSum <- STRef.read bSumRef
              r <- STRef.read rowsRef
              f <- STRef.read fieldsRef
              b <- STRef.read bytesRef
              _ <- STRef.write (r + nRows) rowsRef
              _ <- STRef.write (f + nFields) fieldsRef
              _ <- STRef.write (b + bSum) bytesRef
              pure unit
            case res of
              Left err -> pure (Left err)
              Right _ -> do
                rows <- STRef.read rowsRef
                fields <- STRef.read fieldsRef
                totalBytes <- STRef.read bytesRef
                pure (Right { rows, fields, bytes: totalBytes })
        in
          case stepRes of
            Left err -> do
              log ("BENCH ERROR: " <> showCsvError err)
              Process.exit' 1
            Right st ->
              let
                h = fnv1a32Step accHash st.rows
              in
                loop (i + 1) h (accRows + st.rows) (accFields + st.fields) (accBytes + st.bytes)
      else
        case foldByteChunks cfg chunkSize (\a rec -> a + byteRecordFieldCount rec) 0 bytes of
          Left err -> do
            log ("BENCH ERROR: " <> showCsvError err)
            Process.exit' 1
          Right fields ->
            loop (i + 1) (fnv1a32Step accHash fields) (accRows + fields) accFields accBytes
  loop 0 fnv1a32Init 0 0 0

pathBasename :: String -> String
pathBasename s =
  case CU.lastIndexOf (String.Pattern "/") s of
    Just i -> CU.drop (i + 1) s
    Nothing ->
      case CU.lastIndexOf (String.Pattern "\\") s of
        Just i -> CU.drop (i + 1) s
        Nothing -> s

hasPrefix :: String -> String -> Boolean
hasPrefix p s = isJust (CU.stripPrefix (String.Pattern p) s)

hasSuffix :: String -> String -> Boolean
hasSuffix p s = isJust (CU.stripSuffix (String.Pattern p) s)

isRuntimeBinary :: String -> Boolean
isRuntimeBinary arg0 =
  let
    base = String.toLower (pathBasename arg0)
  in
    base == "node"
      || base == "node.exe"
      || base == "bun"
      || base == "deno"
      || base == "php"
      || base == "php.exe"
      || hasPrefix "python" base
      || hasPrefix "pypy" base

isScriptToken :: String -> Boolean
isScriptToken arg1 =
  let
    lower = String.toLower arg1
  in
    hasSuffix ".js" lower
      || hasSuffix ".mjs" lower
      || hasSuffix ".cjs" lower
      || hasSuffix ".py" lower
      || hasSuffix ".php" lower
      || hasSuffix ".ts" lower
      || arg1 == "-c"
      || arg1 == "-"
      || arg1 == "[eval]"

-- | Normalize `Process.argv` across all 6 backends:
-- | - `purust` duplicates the executable at indices 0 and 1 (`a0 == a1`).
-- | - `purjs` (`node main.mjs`) and `pypurs` (`python3 main.bundle.py`) place
-- |   the runtime binary at index 0 and the script path at index 1.
-- | - `gopurs`, `phpurs`, and `node -e "..."` place user arguments starting at index 1.
extractUserArgs :: Array String -> Array String
extractUserArgs argv =
  case Array.index argv 0, Array.index argv 1 of
    Just a0, Just a1 ->
      if a0 == a1 || (isRuntimeBinary a0 && isScriptToken a1) then
        Array.drop 2 argv
      else
        Array.drop 1 argv
    _, _ -> []

main :: Effect Unit
main = do
  argv <- Process.argv
  let args = extractUserArgs argv
  let cmd = fromMaybe "selftest" (Array.index args 0)
  case cmd of
    "selftest" -> runSelftest
    "parse" -> do
      let path = fromMaybe "" (Array.index args 1)
      let mode = fromMaybe "default" (Array.index args 2)
      runParseFile path mode
    "stream" -> do
      let path = fromMaybe "" (Array.index args 1)
      let cs = fromMaybe 4096 (Array.index args 2 >>= Int.fromString)
      let mode = fromMaybe "default" (Array.index args 3)
      runStreamFile path cs mode
    "roundtrip" -> do
      let path = fromMaybe "" (Array.index args 1)
      let mode = fromMaybe "default" (Array.index args 2)
      runRoundtripFile path mode
    "dump-json" -> do
      let path = fromMaybe "" (Array.index args 1)
      let mode = fromMaybe "default" (Array.index args 2)
      runDumpJson path mode
    "stream-stress" -> do
      let numRows = fromMaybe 30000 (Array.index args 1 >>= Int.fromString)
      let cs = fromMaybe 65536 (Array.index args 2 >>= Int.fromString)
      runStreamStress numRows cs
    "bench" -> do
      let path = fromMaybe "" (Array.index args 1)
      let iters = fromMaybe 10 (Array.index args 2 >>= Int.fromString)
      runBench path 0 iters
    "bench-stream" -> do
      let path = fromMaybe "" (Array.index args 1)
      let cs = fromMaybe 65536 (Array.index args 2 >>= Int.fromString)
      let iters = fromMaybe 10 (Array.index args 3 >>= Int.fromString)
      runBench path cs iters
    "verify-fold" -> do
      let path = fromMaybe "" (Array.index args 1)
      let mode = fromMaybe "flex" (Array.index args 2)
      runVerifyFold path mode
    _ -> do
      log "Usage: purs-csv <selftest|parse|stream|roundtrip|dump-json|stream-stress|bench|bench-stream> [args...]"
      Process.exit' 2
