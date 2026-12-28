# Polypurs Rewrites: Wave 6 Final Benchmarks vs Exact Upstream Native References (All 18 Rewrites)

- **Timestamp:** 2026-12-28 00:15:20 CET
- **Compilers used:** `purjs` (`3ed208a`), `gopurs` (`cb7e3d71` + `gopurs-node-buffer.patch`), `purust` (`044473d` + `purust-node-buffer.patch`), `phpurs` (`41c93fa`), all `--release`
- **Methodology:** Quiet sequential Apple M4 Pro, 1 warmup + 7 rounds median, exact output parity verified across all engines.

## Build & Fix Verification Notes

- **`purs-cmark`**: `{"parity": "PARITY spec=652/652 gfm=69/69 extra=19/19 hash=260f532-cbc299", "purust_threaded_auto": false, "phpurs_release_ok": true}`
- **`purs-toml`**: `{"purust_threaded_auto": false}`
- **`purs-jq`**: `{"gojq_exact_parity": true, "purust_threaded_auto": false}`
- **`purs-prettier`**: `{"purust_threaded_auto": false}`
- **`purs-json`**: `{"purust_threaded_auto": false}`
- **`purs-csv`**: `{"purust_threaded_auto": false}`
- **`purs-deflate`**: `{"purust_threaded_auto": false, "phpurs_release_built": true}`
- **`purs-lz4`**: `{"purust_threaded_auto": false}`
- **`purs-lodepng`**: `{"purust_threaded_auto": false}`
- **`purs-symfony-routing`**: `{"gopurs_release_363": true, "purust_release_363": true, "purust_threaded_auto": false}`
- **`purs-symfony-yaml`**: `{"purust_threaded_auto": false}`
- **`purs-postcss`**: `{"purust_threaded_auto": false}`
- **`purs-ajv`**: `{"purust_threaded_auto": false}`
- **`purs-acorn`**: `{"purust_threaded_auto": false}`
- **`purs-jinja`**: `{"purust_threaded_auto": false}`
- **`purs-pygments`**: `{"purust_threaded_auto": false}`
- **`purs-black`**: `{"purust_threaded_auto": false}`
- **`purs-simdjson`**: `{"purust_threaded_auto": false}`

## `cmark`: CommonMark 0.31.2 (115 KB corpus, 30 iters)

Load before run: `6.82 / 17.42` | Default iterations: `30`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `goldmark (Go)` | in-proc loop | 30 | 91.50 | 3.050 | 91.06 | 91.92 |
| `marked (JS)` | in-proc loop | 30 | 183.48 | 6.116 | 170.99 | 189.21 |
| `pulldown-cmark (Rust)` | in-proc loop | 30 | 19.56 | 0.652 | 19.31 | 19.98 |
| `purjs (fixed)` | CLI wall | 30 | 165.62 | 5.521 | 163.57 | 168.11 |
| `gopurs (fixed)` | CLI wall | 30 | 59.92 | 1.997 | 56.65 | 60.62 |
| `purust (fixed)` | CLI wall | 30 | 26.94 | 0.898 | 25.93 | 27.27 |
| `phpurs (fixed --release)` | CLI wall | 30 | 1159.38 | 38.646 | 921.72 | 1343.32 |

## `toml`: TOML 1.0 parse+encode (37.7 KB, 200 iters)

Load before run: `6.68 / 15.02` | Default iterations: `200`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `go-toml/v2 (Go)` | CLI wall | 200 | 161.83 | 0.809 | 158.62 | 164.56 |
| `purjs (fixed)` | CLI wall | 200 | 222.10 | 1.111 | 217.79 | 230.94 |
| `gopurs (fixed)` | CLI wall | 200 | 157.54 | 0.788 | 156.40 | 175.08 |
| `purust (fixed)` | CLI wall | 200 | 133.54 | 0.668 | 131.45 | 142.44 |

## `jq`: jq 4-query suite (orders agg, tree walk, VM qsort, path updates)

Load before run: `5.89 / 13.92` | Default iterations: `1`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `gojq (Go)` | CLI wall | 1 | 5.82 | 5.821 | 5.33 | 6.50 |
| `purjs (fixed)` | CLI wall | 1 | 65.10 | 65.100 | 63.26 | 69.14 |
| `gopurs (fixed)` | CLI wall | 1 | 8.59 | 8.590 | 8.29 | 10.87 |
| `purust (fixed)` | CLI wall | 1 | 6.15 | 6.146 | 5.56 | 6.74 |

## `prettier`: Prettier Doc IR formatter (exact W1..W4 JSON+TS @ width 80 & 40)

Load before run: `6.62 / 12.61` | Default iterations: `1`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `Prettier 3.9.4 (JS)` | CLI wall | 1 | 252.62 | 252.617 | 246.64 | 266.55 |
| `purjs (fixed)` | CLI wall | 1 | 119.64 | 119.637 | 118.06 | 122.43 |
| `gopurs (fixed)` | CLI wall | 1 | 56.62 | 56.624 | 53.76 | 60.02 |
| `purust (fixed)` | CLI wall | 1 | 39.82 | 39.824 | 39.62 | 40.46 |

## `postcss`: CSS parse+transform+stringify (130.5 KB, 100 iters)

Load before run: `5.23 / 11.6` | Default iterations: `100`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `PostCSS (JS)` | in-proc loop | 100 | 385.99 | 3.860 | 365.46 | 417.17 |
| `purjs (fixed)` | in-proc loop | 100 | 87.00 | 0.870 | 84.00 | 105.00 |
| `gopurs (fixed)` | in-proc loop | 100 | 77.00 | 0.770 | 72.00 | 79.00 |
| `purust (fixed)` | in-proc loop | 100 | 51.00 | 0.510 | 51.00 | 52.00 |

## `ajv`: JSON Schema Draft-07 validation (4 schemas, 2k docs, 500 iters = 1M)

Load before run: `5.21 / 10.89` | Default iterations: `500`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `Ajv 8.21 (JS)` | in-proc loop | 500 | 633.37 | 1.267 | 625.96 | 639.35 |
| `purjs (fixed)` | in-proc loop | 500 | 306.49 | 0.613 | 303.31 | 371.47 |
| `gopurs (fixed)` | in-proc loop | 500 | 251.09 | 0.502 | 249.92 | 252.06 |
| `purust (fixed)` | in-proc loop | 500 | 240.43 | 0.481 | 239.07 | 246.77 |

## `acorn`: ECMAScript 2022 ESTree parse (150.8 KB bundle, 50 iters)

Load before run: `4.87 / 9.96` | Default iterations: `50`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `Acorn 8.19 (JS)` | in-proc loop | 50 | 343.34 | 6.867 | 334.43 | 353.39 |
| `purjs (fixed)` | in-proc loop | 50 | 151.00 | 3.020 | 150.00 | 154.00 |
| `gopurs (fixed)` | in-proc loop | 50 | 117.00 | 2.340 | 115.00 | 119.00 |
| `purust (fixed)` | in-proc loop | 50 | 52.00 | 1.040 | 51.00 | 52.00 |

## `json-twitter.json`: JSON DOM parse+stringify (twitter.json, 20 iters)

Load before run: `4.82 / 9.78` | Default iterations: `20`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `serde_json (Rust)` | CLI wall | 20 | 35.92 | 1.796 | 34.98 | 36.59 |
| `purjs (fixed)` | CLI wall | 20 | 140.96 | 7.048 | 139.71 | 142.51 |
| `gopurs (fixed)` | CLI wall | 20 | 68.90 | 3.445 | 67.59 | 70.87 |
| `purust (fixed)` | CLI wall | 20 | 39.53 | 1.976 | 36.27 | 48.99 |

## `json-citm_catalog.json`: JSON DOM parse+stringify (citm_catalog.json, 20 iters)

Load before run: `4.79 / 9.53` | Default iterations: `20`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `serde_json (Rust)` | CLI wall | 20 | 57.63 | 2.882 | 57.23 | 58.00 |
| `purjs (fixed)` | CLI wall | 20 | 190.43 | 9.522 | 188.10 | 206.31 |
| `gopurs (fixed)` | CLI wall | 20 | 76.19 | 3.810 | 75.18 | 76.86 |
| `purust (fixed)` | CLI wall | 20 | 52.36 | 2.618 | 51.82 | 52.63 |

## `json-canada.json`: JSON DOM parse+stringify (canada.json, 20 iters)

Load before run: `4.37 / 9.12` | Default iterations: `20`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `serde_json (Rust)` | CLI wall | 20 | 146.98 | 7.349 | 145.91 | 148.62 |
| `purjs (fixed)` | CLI wall | 20 | 525.17 | 26.258 | 507.48 | 534.86 |
| `gopurs (fixed)` | CLI wall | 20 | 167.76 | 8.388 | 165.35 | 169.97 |
| `purust (fixed)` | CLI wall | 20 | 141.72 | 7.086 | 140.42 | 142.49 |

## `csv`: Streaming CSV parse (4.09 MB / 60k rows, 20 iters)

Load before run: `4.12 / 8.84` | Default iterations: `20`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `rust-csv (Rust)` | in-proc loop | 20 | 60.69 | 3.034 | 60.21 | 61.31 |
| `purjs (fixed)` | in-proc loop | 20 | 228.04 | 11.402 | 224.56 | 235.98 |
| `gopurs (fixed)` | in-proc loop | 20 | 119.43 | 5.972 | 116.97 | 182.66 |
| `purust (fixed)` | in-proc loop | 20 | 53.44 | 2.672 | 53.11 | 61.04 |

## `deflate`: DEFLATE/gzip L6 compress+decompress+CRC32 (54.9 KiB, 100 iters)

Load before run: `4.27 / 8.71` | Default iterations: `100`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `libdeflate (C -O3)` | in-proc loop | 100 | 37.47 | 0.375 | 35.59 | 40.15 |
| `zlib (C -O3)` | in-proc loop | 100 | 107.75 | 1.078 | 100.83 | 113.20 |
| `purjs (fixed)` | CLI wall | 100 | 233.29 | 2.333 | 224.85 | 237.06 |
| `gopurs (fixed)` | CLI wall | 100 | 145.46 | 1.455 | 141.15 | 147.10 |
| `purust (fixed)` | CLI wall | 100 | 84.76 | 0.848 | 81.84 | 89.58 |
| `phpurs (fixed --release)` | CLI wall | 100 | 1131.72 | 11.317 | 1119.12 | 1157.60 |

## `lz4`: LZ4 frame compress+decompress+xxHash32 (512 KiB, 40 iters)

Load before run: `4.42 / 8.53` | Default iterations: `40`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `liblz4 (C -O3)` | in-proc loop | 40 | 20.06 | 0.502 | 19.85 | 20.39 |
| `purjs (fixed)` | CLI wall | 40 | 229.25 | 5.731 | 224.75 | 230.83 |
| `gopurs (fixed)` | CLI wall | 40 | 77.68 | 1.942 | 76.94 | 79.24 |
| `purust (fixed)` | CLI wall | 40 | 32.92 | 0.823 | 32.82 | 33.64 |

## `lodepng`: PNG encode+decode+CRC32 (256x256 RGBA8, 20 iters in-RAM)

Load before run: `4.43 / 8.4` | Default iterations: `20`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `lodepng (C -O3)` | in-proc loop | 20 | 152.23 | 7.611 | 151.12 | 152.88 |
| `purjs (fixed)` | in-proc loop | 20 | 121.57 | 6.079 | 117.94 | 124.51 |
| `gopurs (fixed)` | in-proc loop | 20 | 82.49 | 4.125 | 81.55 | 84.60 |
| `purust (fixed)` | in-proc loop | 20 | 44.78 | 2.239 | 44.03 | 45.02 |

## `simdjson-twitter.json`: Flat-tape JSON parse+walk (twitter.json, 50 iters)

Load before run: `4.55 / 8.35` | Default iterations: `50`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `simdjson 3.13 (C++ -O3)` | in-proc loop | 50 | 9.95 | 0.199 | 9.79 | 10.10 |
| `purjs (fixed)` | in-proc loop | 50 | 53.09 | 1.062 | 49.15 | 58.33 |
| `gopurs (fixed)` | in-proc loop | 50 | 39.53 | 0.791 | 39.11 | 40.22 |
| `purust (fixed)` | in-proc loop | 50 | 23.33 | 0.467 | 22.93 | 24.24 |

## `simdjson-citm_catalog.json`: Flat-tape JSON parse+walk (citm_catalog.json, 50 iters)

Load before run: `4.32 / 8.18` | Default iterations: `50`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `simdjson 3.13 (C++ -O3)` | in-proc loop | 50 | 23.80 | 0.476 | 23.59 | 23.90 |
| `purjs (fixed)` | in-proc loop | 50 | 96.46 | 1.929 | 92.61 | 112.86 |
| `gopurs (fixed)` | in-proc loop | 50 | 70.35 | 1.407 | 69.51 | 71.30 |
| `purust (fixed)` | in-proc loop | 50 | 39.82 | 0.796 | 39.23 | 40.49 |

## `simdjson-canada.json`: Flat-tape JSON parse+walk (canada.json, 50 iters)

Load before run: `4.29 / 8.11` | Default iterations: `50`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `simdjson 3.13 (C++ -O3)` | in-proc loop | 50 | 90.05 | 1.801 | 89.99 | 91.69 |
| `purjs (fixed)` | in-proc loop | 50 | 237.03 | 4.741 | 233.92 | 246.63 |
| `gopurs (fixed)` | in-proc loop | 50 | 155.19 | 3.104 | 154.46 | 155.98 |
| `purust (fixed)` | in-proc loop | 50 | 109.14 | 2.183 | 108.35 | 110.84 |

## `pygments`: Syntax highlighting HTML (100.7 KB Py+JSON+JS corpus)

Load before run: `4.59 / 8.11` | Default iterations: `100`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `Pygments 2.21 (Python)` | in-proc loop | 15 | 895.98 | 59.732 | 887.19 | 915.43 |
| `purjs (fixed)` | CLI wall | 100 | 308.75 | 3.088 | 300.73 | 365.96 |
| `gopurs (fixed)` | CLI wall | 100 | 203.29 | 2.033 | 198.77 | 207.29 |
| `purust (fixed)` | CLI wall | 100 | 152.71 | 1.527 | 151.30 | 154.75 |

## `jinja`: Jinja2 template rendering (base+partials+macros+240 items -> 151 KB HTML)

Load before run: `4.68 / 7.95` | Default iterations: `100`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `Jinja2 3.1 (Python)` | in-proc loop | 50 | 258.33 | 5.167 | 255.97 | 260.36 |
| `purjs (fixed)` | CLI wall | 100 | 158.93 | 1.589 | 157.57 | 204.05 |
| `gopurs (fixed)` | CLI wall | 100 | 132.80 | 1.328 | 131.31 | 135.55 |
| `purust (fixed)` | CLI wall | 100 | 127.68 | 1.277 | 127.04 | 129.43 |

## `pyyaml`: YAML parse+dump (bench-large.yaml 40 KB, 3 docs / 4,028 nodes)

Load before run: `4.79 / 7.92` | Default iterations: `40`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `PyYAML 6.0 Safe (Python)` | in-proc loop | 10 | 1007.41 | 100.741 | 991.26 | 1184.49 |
| `PyYAML 6.0 CSafe (C libyaml)` | in-proc loop | 20 | 256.55 | 12.828 | 255.97 | 260.72 |
| `purjs (fixed)` | CLI wall | 40 | 159.61 | 3.990 | 158.77 | 163.62 |
| `gopurs (fixed --release)` | CLI wall | 40 | 116.23 | 2.906 | 115.07 | 119.14 |
| `purust (fixed --release)` | CLI wall | 40 | 149.17 | 3.729 | 148.11 | 150.41 |
| `phpurs (fixed --release)` | CLI wall | 20 | 587.90 | 29.395 | 583.03 | 602.14 |

## `black`: Python formatter (85.3 KB codebase, line_length=88)

Load before run: `5.37 / 7.57` | Default iterations: `40`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `Black 25.11 (Python)` | in-proc loop | 5 | 2870.77 | 574.154 | 2832.42 | 3008.93 |
| `purjs (fixed)` | CLI wall | 40 | 290.48 | 7.262 | 282.98 | 295.29 |
| `gopurs (fixed)` | CLI wall | 40 | 284.36 | 7.109 | 279.60 | 344.38 |
| `purust (fixed)` | CLI wall | 40 | 213.59 | 5.340 | 205.83 | 218.10 |

## `symfony-routing`: 500-route match+generate (200 iters = 7,600 ops, all --release)

Load before run: `5.63 / 7.25` | Default iterations: `200`

| Target | Metric | Iters | Median Total (ms) | Per-Iter (ms) | Min (ms) | Max (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `symfony/routing 8.2 (PHP JIT OFF)` | CLI wall | 200 | 73.07 | 0.365 | 72.34 | 74.82 |
| `symfony/routing 8.2 (PHP JIT ON)` | CLI wall | 200 | 124.86 | 0.624 | 122.42 | 131.85 |
| `purjs (fixed)` | CLI wall | 200 | 144.56 | 0.723 | 138.49 | 189.04 |
| `gopurs (fixed --release)` | CLI wall | 200 | 109.50 | 0.547 | 105.38 | 115.15 |
| `purust (fixed --release)` | CLI wall | 200 | 57.79 | 0.289 | 57.12 | 59.29 |
| `phpurs (fixed --release)` | CLI wall | 200 | 719.15 | 3.596 | 709.80 | 742.60 |

