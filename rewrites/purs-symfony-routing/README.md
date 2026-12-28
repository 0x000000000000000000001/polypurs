# purs-symfony-routing

A pure, zero-FFI PureScript 0.15 rewrite of [`symfony/routing`](https://github.com/symfony/routing) (v8.2 semantics): route compiler, static fast-map, order-preserving compressed radix/prefix tree, fast-path parameter matchers + PCRE-subset regex engine (Thompson NFA + ordered backtracking), redirectable URL matcher, and reverse URL generator.

## Architecture

All core routing, encoding, regex matching, radix-tree compilation, and URL generation logic lives in `src/Symfony/Routing/` with zero manual FFI and zero external regex engine dependencies:

- `src/Symfony/Routing/Types.purs`: Core ADTs and records (`Route`, `RouteCollection`, `RequestContext`, `MatchResult`, `ReferenceType`, `StrictMode`, `QueryValue`, `ParamMapping`, `CompileError`, `GenerateError`), stable priority sorting, alias chain resolution with cycle detection, and insertion-order-preserving association lists.
- `src/Symfony/Routing/Encoding.purs`: Pure UTF-8 byte/codepoint codec, stack-safe `ST.for`/`ST.while` RFC 3986 `rawUrlDecode` / `rawUrlDecodeBytes` / `rawUrlEncode`, Symfony path `decodedChars` and `QUERY_FRAGMENT_DECODED`, `httpBuildQuery` (scalars, lists, nested maps), byte- and string-level dot-segment detection and encoding (`%2E`, `%2E%2E`), leading `//` / `/\` redirect sanitization (`%2F`, `%5C`), forbidden host character + IDNA dot checks, and pure RFC 4291 IPv6 literal validation (including IPv4-mapped IPv6).
- `src/Symfony/Routing/UnicodeTables.purs`: Full PCRE2-exact Unicode General Category tables (`Lu`, `Ll`, `L`, `M`, `N`, `P`, `S`, `Z`) across all 1,114,112 code points (`0x0000..0x10FFFF`) using stride-2 collapsed disjoint ranges with O(log R) binary search.
- `src/Symfony/Routing/Regex.purs`: Two-tier pure PureScript matcher:
  - **Tier 1 (`FastMatcher`)**: Zero-VM linear scanners for `[^/]++` (`FastNotSep`), `[^/.]++` (`FastNotTwoSeps`), `.+`/`.`/`.*` (`FastAny`), arbitrary ASCII/POSIX character classes + quantifiers via 5x26-bit bitsets (`FastAsciiBitset`), and exact literal alternations (`FastLiterals`). Handles 84.5% of parameters in our 500-route fixture without invoking the regex engine.
  - **Tier 2 (`FastGeneral`)**: Full PCRE-subset parser (including POSIX classes `[[:digit:]]`/`[[:^digit:]]`, bare and scoped inline case flags `(?i)`/`(?-i)`/`(?i:...)`/`(?-i:...)`, `{,n}` quantifiers, strict validation rejecting invalid leading quantifiers, reversed braces, and backreferences), full Unicode property tables (`\pL`, `\pLu`, `\pLl`, `\pM`, `\pN`, `\pP`, `\pS`, `\pZ`), Thompson NFA for guaranteed linear-time lookaround-free anchored checks, and stack-safe memoized PCRE-ordered backtracking (`evalSeq`/`evalRepeat` with explicit heap stacks and visited-state tables preventing ReDoS catastrophic backtracking and call-stack overflow). Supports both byte mode (`utf8 = false`) and Unicode codepoint mode (`utf8 = true`).
- `src/Symfony/Routing/Compiler.purs`: Exact `RouteCompiler` semantics: inline `{!var:target.prop<regex>?default}` extraction, requirement sanitization (`^`, `\A`, `$`, `\z`), compile-time validation (digit start, >32 bytes, duplicate variables, reserved `_fragment`/`_controller`/`_firewall`/`_firewall_context`, mapped reserved attributes, `RedirectController` open-redirect target protection on path and host, and implicit UTF-8 guard), host compilation before localized `_locale` inlining, separator scanning (`/,;.:-_~+*=@|`), `firstOptional`, `staticPrefix`, capturing-to-non-capturing conversion, `{!var}` trailing-var rules, and canonical regex generation.
- `src/Symfony/Routing/RadixTree.purs`: Power-of-two FNV/DJB2-style static route fast-map (`StaticMap`) plus an order-preserving compressed Radix / Prefix Tree (`RadixNode`) keyed by full Unicode code points (decoding UTF-16 surrogate pairs for non-BMP astral prefixes), with binary-searched children, zero-allocation slice prefix checks (`matchesEdgeAt`), and stack-safe priority/declaration-order merging.
- `src/Symfony/Routing/Matcher.purs`: Exact `CompiledUrlMatcher` + `RedirectableCompiledUrlMatcher` semantics: stack-safe O(N) static vs dynamic shadow partitioning (`groupStaticRoutes`), `rawurldecode` once with raw decoded byte preservation (rejecting invalid UTF-8 bytes on `utf8 = true` routes while matching single raw bytes on `utf8 = false` routes), dot-segment rejection, trailing-slash + trailing-var disambiguation, `HEAD -> GET` canonicalization, `405 MethodNotAllowed` aggregation, `404 ResourceNotFound`, `NoConfiguration`, and `GET`/`HEAD` trailing-slash + scheme redirection.
- `src/Symfony/Routing/Generator.purs`: Exact `UrlGenerator` semantics: localized route + region fallback (`fr_FR -> fr`) with empty `_locale` fallback and circular-alias propagation, alias resolution, right-to-left optional omission (`!important`, `null` default loose/string equality with `""`), lookaround-stripped requirement checking (`Strict` / `NonStrict` / `Unchecked`), cross-boundary dot-segment and forbidden-host guards, `AbsoluteUrl` / `AbsolutePath` / `NetworkPath` / `RelativePath` (including `getRelativePath`), `_query` merging, and `_fragment` encoding.
- `src/Symfony/Routing/Fixtures.purs` & `src/Symfony/Routing/TestSuite.purs`: Realistic 500-route application table + 363 deterministic conformance, adversarial edge-case, stack-safety, ReDoS, and round-trip tests (12/12 mutation score).

## Intentional Out-of-Scope Omissions

- **`Route::condition` (`symfony/expression-language`)**: Upstream Symfony optionally evaluates arbitrary PHP ExpressionLanguage strings attached to routes (requiring the separate `symfony/expression-language` component and runtime `Request` objects). This pure zero-FFI routing library intentionally omits `Route::condition` expression evaluation and focuses on complete static/dynamic route compilation, radix/regex matching, redirection, and URL generation.

## Running Tests & Parity Verification

```bash
# Run official purs JS build, 363-test conformance suite, and live Symfony 8.2 PHP oracle (183 checks, if available)
./test.sh

# Cross-compile and verify 100% bit-exact parity across all 6 backends (purs JS, purjs, gopurs, purust, phpurs, pypurs)
./test-backends.sh --dev
./test-backends.sh --release

# Quiet sequential benchmark vs upstream PHP symfony/routing v8.2.2 (with cross-engine checksum verification)
./bench.sh 200
```

See [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md) for empirical codegen diagnostics across all backends and [SUMMARY.md](SUMMARY.md) for full test counts, backend matrix, and LOC metrics.
