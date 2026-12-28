# Polypurs Rewrites: From Haskell Quiet Sequential Benchmarks vs GHC 9.10.3 `-O2` (Apple M4)

- **Timestamp:** 2026-12-28 04:23:28 CET
- **Reference:** `GHC 9.10.3 -O2`
- **PureScript compilers:** `purjs @ 43bfada`, `gopurs @ 8c568257 + gopurs-node-buffer.patch`, `purust @ 044473d + purust-node-buffer.patch` (all `--release`, 100% pure zero-FFI PureScript)
- **Methodology:** Quiet sequential Apple M4 Pro, 1 warmup + 7 rounds median (3 rounds for 8-graph `salmon` suite), 100% exact digest / diagnostic / SHA-256 / byte-identical HTML5 parity verified across all 4 engines.

## Summary (Per-Iteration Median ms & Ratio vs GHC 9.10.3 `-O2`)

| Tool -> PureScript Rewrite | GHC 9.10.3 `-O2` | `purjs` (`43bfada`) | `gopurs` (`8c568257`) | `purust` (`044473d`) |
| --- | ---: | ---: | ---: | ---: |
| `hadolint/hadolint` -> `purs-hadolint` (30 Dockerfiles, 65 `DL*` rules; `dl-only` ref, full w/ SC = 941.04 ms) | 138.19 ms | 17.25 ms (0.12x) | 9.41 ms (0.07x) | 7.95 ms (0.06x) |
| `dhall-lang/dhall-haskell` -> `purs-dhall` (8 programs parse+typecheck+NbE+CBOR/SHA-256) | 18.06 ms | 2.47 ms (0.14x) | 2.76 ms (0.15x) | 4.19 ms (0.23x) |
| `jgm/pandoc` -> `purs-pandoc` (12 docs CommonMark->AST->4 filters->HTML5) | 78.45 ms | 20.40 ms (0.26x) | 13.10 ms (0.17x) | 14.20 ms (0.18x) |
| `lucasdicioccio/salmon` -> `purs-salmon` (`round1`, same layout as GHC, 8-graph suite) | 12267.01 ms | *(6/8, SO 100k chain)* | 8101.70 ms (0.66x) | 11767.69 ms (0.96x) |
| `lucasdicioccio/salmon` -> `purs-salmon` (`DagCompact`, flat array, 8-graph suite) | 12267.01 ms | 2185.88 ms (0.18x) | 4462.98 ms (0.36x) | 6310.04 ms (0.51x) |

## `purs-salmon` Per-Graph Breakdown (fold time in ms)

| Graph | GHC 9.10.3 `-O2` | `gopurs` r1 | `purust` r1 | `purjs` compact | `gopurs` compact | `purust` compact |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `chain:100000:0` | 821.09 | 523.69 | 559.35 | 83.71 | 126.21 | 154.48 |
| `fan:100000:0` | 1164.80 | 317.70 | 725.92 | 91.68 | 124.47 | 146.77 |
| `tree2:100000:0` | 889.68 | 393.91 | 586.65 | 84.02 | 133.16 | 161.80 |
| `diamonds2:100000:0` | 1235.76 | 670.86 | 845.82 | 131.33 | 228.05 | 269.32 |
| `layered8x2:100000:0` | 1448.13 | 855.05 | 1169.99 | 213.35 | 350.47 | 540.10 |
| `random8x3:100000:0` | 2294.19 | 1767.99 | 2375.00 | 522.48 | 1009.67 | 1296.81 |
| `random8x3:30001:100` | 1188.75 | 1096.69 | 1319.94 | 326.72 | 638.80 | 812.06 |
| `dense32:3201:0` | 3224.62 | 2475.82 | 4185.03 | 732.59 | 1852.15 | 2928.71 |
| **`chain:1000000:0` (1M)** | **16880.94** | *(SO 1GB stack)* | **8803.22** | **920.03** | **1729.80** | **1697.52** |
