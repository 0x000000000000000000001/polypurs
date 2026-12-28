# purs-hadolint

A 100% pure, zero-FFI PureScript rewrite of [`hadolint/hadolint`](https://github.com/hadolint/hadolint) (Dockerfile linter, v2.17.0 semantics, excluding ShellCheck `SC*` rules).

## Architecture

- [`src/Hadolint/Ast.purs`](src/Hadolint/Ast.purs): Complete Dockerfile AST (`FROM`, `RUN`, `CMD`, `ENTRYPOINT`, `SHELL`, `LABEL`, `ENV`, `EXPOSE`, `ADD`, `COPY`, `VOLUME`, `USER`, `WORKDIR`, `ARG`, `ONBUILD`, `STOPSIGNAL`, `HEALTHCHECK`, `MAINTAINER`, parser directives `# escape=` / `# syntax=`, comments, BuildKit `--mount` / `--platform` / `--from` / `--chown` / `--chmod` / `--link` flags).
- [`src/Hadolint/Parser.purs`](src/Hadolint/Parser.purs): Pure combinator Dockerfile parser supporting parser directives, custom escape characters, line continuations with interleaved comments, heredocs (`<<EOF`, `<<-EOF`, `<<'EOF'`, `<<EOF bash`, `COPY <<EOF`), JSON exec-form arrays, legacy and `key=value` `ENV`/`LABEL` forms, and recursive `ONBUILD`.
- [`src/Hadolint/Shell.purs`](src/Hadolint/Shell.purs): Pure POSIX shell command and pipeline extractor (no ShellCheck FFI), handling quotes, escapes, `$VAR` -> `${VAR}` normalization, `$(...)` / backtick command substitutions, pipelines, redirections, env assignments, control keywords, and heredoc `set -o pipefail` detection.
- [`src/Hadolint/Pragma.purs`](src/Hadolint/Pragma.purs): Inline `# hadolint ignore=...`, stage `# hadolint stage ignore=...`, global `# hadolint global ignore=...`, and `# hadolint shell=...` pragma parsers.
- [`src/Hadolint/Rule.purs`](src/Hadolint/Rule.purs): Fold-based rule engine (`simpleRule`, `customRule`, `veryCustomRule`, `onbuild`).
- [`src/Hadolint/Rules/Docker.purs`](src/Hadolint/Rules/Docker.purs), [`src/Hadolint/Rules/Shell.purs`](src/Hadolint/Rules/Shell.purs), [`src/Hadolint/Rules/PackageManagers.purs`](src/Hadolint/Rules/PackageManagers.purs), [`src/Hadolint/Rules.purs`](src/Hadolint/Rules.purs): 65 faithful `DL*` rules (`DL1001`, `DL3000`-`DL3004`, `DL3006`-`DL3016`, `DL3018`-`DL3030`, `DL3032`-`DL3038`, `DL3040`-`DL3048`, `DL3057`, `DL3059`-`DL3070`, `DL4000`, `DL4001`, `DL4003`-`DL4006`).
- [`src/Hadolint/Formatter.purs`](src/Hadolint/Formatter.purs): Exact Hadolint TTY (`--no-color`) and JSON formatters.
- [`src/Main.purs`](src/Main.purs): Multi-file CLI linter and in-process `bench` runner.
- [`test/Test/Main.purs`](test/Test/Main.purs): 66 unit tests covering parser features, pragmas, and rules.
- [`fixtures/`](fixtures/): 30 realistic multi-stage Dockerfiles (95.4 KB total, 348 diagnostics across all 62 active default `DL*` rules, 0 `SC*` warnings).

## Usage

```bash
spago build
spago test
./test.sh
```

## Verified 4-Way Parity and Initial Apple M4 Timings

Verified 100% exact diagnostic parity (30 files, 348 diagnostics, 62 distinct `DL*` rules, 0 `SC*` warnings, deterministic bench checksum `7069670`) against upstream Haskell `hadolint` 2.17.0 compiled with GHC 9.10.3 `-O2`.

### Workload A: In-process parse + lint (10 iterations x 30 Dockerfiles = 300 files, 954 KB, 7-round median)

| Target | Median (ms) | Min (ms) | Max (ms) | Speedup vs GHC dl-only | Speedup vs GHC full |
| --- | ---: | ---: | ---: | ---: | ---: |
| GHC 9.10.3 `-O2` `hadolint-bench` full (`-N1`, incl. ShellCheck) | 10088.94 | 9599.64 | 10199.97 | 0.11x | 1.00x |
| GHC 9.10.3 `-O2` `hadolint-bench` dl-only (`-N1`, 65 `DL*` rules) | 1117.15 | 1109.56 | 1151.35 | 1.00x | 9.03x |
| `purjs` (`3ed208a`, Node) | 183.52 | 180.66 | 188.23 | 6.09x | 54.97x |
| `gopurs` (`cb7e3d71`, Go arm64) | 170.84 | 162.75 | 185.04 | 6.54x | 59.05x |
| `purust` (`044473d`, Rust arm64) | 81.07 | 80.14 | 82.05 | 13.78x | 124.45x |

### Workload B: End-to-end CLI on all 30 Dockerfiles (95.4 KB, 348 diagnostics, 7-round median)

| Target | Median (ms) | Min (ms) | Max (ms) |
| --- | ---: | ---: | ---: |
| GHC 9.10.3 `-O2` `hadolint` CLI (`-N1`) | 985.46 | 962.97 | 1004.58 |
| GHC 9.10.3 `-O2` `hadolint` CLI (`-N5` default) | 273.68 | 255.54 | 279.01 |
| `purjs` CLI (`3ed208a`, Node) | 91.60 | 89.71 | 93.78 |
| `gopurs` CLI (`cb7e3d71`, Go arm64) | 21.70 | 21.16 | 23.16 |
| `purust` CLI (`044473d`, Rust arm64) | 11.79 | 11.69 | 12.11 |
