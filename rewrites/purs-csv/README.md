# `purs-csv`

A pure, zero-FFI PureScript 0.15 RFC 4180 and BurntSushi `rust-csv`-compatible streaming CSV parser and writer.

## Architecture

All core parsing, validation, and serialization logic is implemented in 100% pure PureScript under `src/Csv/` with zero manual FFI:

- `src/Csv/Types.purs`: `ReaderConfig`, `WriterConfig`, `Terminator` (`CRLF` / `Any Int`), `WriteTerminator`, `Trim` (`TrimNone` / `TrimHeaders` / `TrimFields` / `TrimAll`), `QuoteStyle` (`QuoteNecessary` / `QuoteAlways` / `QuoteNonNumeric` / `QuoteNever`), `Position`, `CsvError`, and BurntSushi-style contiguous `ByteRecord` (`bytes` + `ends` offsets).
- `src/Csv/Core.purs`: BurntSushi `csv-core`-compatible streaming byte DFA with a 256-entry equivalence class table (`classes`), a 63-entry packed `(state * 7 + class) -> (nextState << 4 | action)` transition table (`trans`), pure tail-recursive bulk `scanUnquotedRun` / `scanQuotedPlainRun` / `scanCommentRun` fast paths, chunk-boundary-safe UTF-8 BOM stripping, and both bulk chunk streaming (`feedChunkCore` / `finishCore`) and single-record stepping (`readRecordStep`).
- `src/Csv/Reader.purs`: High-level streaming and batch reader (`StreamReader`, `feedChunk`, `finishStream`, `foldByteChunks`, `parseBytes`, `parseString`, `parseWithHeaders`, `parseHeaderMaps`, `buildHeaderIndex`, `getFieldByName`, `recordToAssoc`, `recordToMap`) with strict/flexible field count enforcement, whitespace trimming, and strict RFC 3629 UTF-8 decoding.
- `src/Csv/Writer.purs`: Streaming and batch CSV writer (`StreamWriter`, `writeByteRecord`, `writeStringRecord`, `writeHeaderMap`, `writeBytes`, `writeString`, `writeWithHeaders`) supporting all four `QuoteStyle` modes (including the single-empty-field `""` preservation rule), doubled quotes and backslash escapes, custom delimiters/terminators, and strict/flexible column validation.
- `src/Csv/Utf8.purs`: Pure RFC 3629 UTF-8 validator, ASCII whitespace trimmer, numeric field classifier (`QuoteNonNumeric`), and UTF-8 byte/string bridge.
- `src/Csv/Digest.purs`: Overflow-safe 32-bit FNV-1a and Adler-32 deterministic hashing (bit-exact across JS, Go, Rust, PHP, and Python).
- `src/Csv/Suite.purs`: 477-case conformance, edge-case, adversarial regression, streaming chunk-invariance, and 250-case randomized round-trip fuzzing suite (covering `WriteLF`, `WriteCRLF`, `WriteCR`, and `WriteAny`).
- `src/Main.purs`: Cross-backend raw-byte CLI (`selftest`, `parse`, `stream`, `roundtrip`, `dump-json`, `stream-stress`, `bench`, `bench-stream`) with RFC 8259 JSON escaping and normalized `argv` handling across all 6 backends.

## Usage & Verification

```bash
# Run full test suite (477 core/regression/fuzz + 172 3-way differential/CLI + 2.07 MB streaming)
./test.sh

# Run cross-backend parity verification across all 6 backends (purs JS, purjs, gopurs, purust, phpurs, pypurs)
./test-backends.sh --release

# Quiet sequential benchmark comparing all 6 backends vs Go encoding/csv and Python C _csv
./bench.sh 5
```

See [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md) for empirical codegen analysis across all 6 backends and [SUMMARY.md](SUMMARY.md) for test counts, backend matrix, and LOC comparisons.
