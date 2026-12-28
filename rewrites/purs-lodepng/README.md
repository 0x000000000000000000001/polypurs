# `purs-lodepng`

Pure zero-FFI PureScript 0.15 PNG encoder and decoder targeting `lvandeve/lodepng` for the `polypurs` Rewrite Benchmark Roadmap.

## Features

- **100% pure PureScript core (zero manual FFI):** bundles pure RFC 1951 (DEFLATE, with bounded output-limit protection against decompression bombs), RFC 1950 (zlib), ISO 3309 CRC-32, and Adler-32 modules (`Codec.Deflate.*`) alongside the full PNG codec (`Codec.PNG.*`) so this repository is completely standalone.
- **Chunk parser & emitter (`Codec.PNG.Chunks`):** strict 8-byte PNG signature validation, `IHDR`, `PLTE`, `tRNS` (with ISO/IEC 15948 11.3.2.1 range checks and empty Indexed `tRNS` normalization), multi-chunk consecutive `IDAT`, `IEND` structural framing, unknown critical chunk rejection, unknown ancillary chunk CRC-32 validation, and configurable `IDAT` chunk splitting.
- **All 5 PNG scanline filters + adaptive selection (`Codec.PNG.Filter`):** `None` (0), `Sub` (1), `Up` (2), `Average` (3), `Paeth` (4), plus overflow-safe `FilterAdaptiveMinSum` (minimum absolute signed-byte sum with early exit) and `FilterAuto`.
- **All 15 valid `(colorType, bitDepth)` combinations (`Codec.PNG.Types`, `Codec.PNG.Pixel`):**
  - Grayscale (`0`): 1, 2, 4, 8, 16-bit
  - Truecolor RGB (`2`): 8, 16-bit
  - Indexed (`3`): 1, 2, 4, 8-bit (`PLTE` + optional `tRNS`)
  - Grayscale + Alpha (`4`): 8, 16-bit
  - RGBA (`6`): 8, 16-bit
  - Lossless native `decodePng` / `encodePng` plus normalized `toRGBA8` (`decodeRGBA8`) and 16-bit big-endian `toRGBA16` (`decodeRGBA16`).
- **Full Adam7 interlacing (`Codec.PNG.Adam7`):** both encode and decode for byte-aligned (8/16-bit) and sub-byte MSB-first bit-packed (1/2/4-bit) images, including `1x1` and arbitrary odd dimensions with empty passes.

## Commands

```bash
# Build and run all 566 deterministic checks (325 Test.Main + 223 libpng/Go/PHP-GD/ImageMagick/sips interop + 18 CLI)
./test.sh

# Cross-compile and verify bit-exact parity across all 6 PureScript backends
./test-backends.sh

# Quiet sequential in-RAM benchmark vs native libpng (C -O3) and Go stdlib image/png
BENCH_ITERS=20 ./bench.sh
```

## CLI Usage

```text
info <in.png>
decode <in.png> <out.rgba8>
decode16 <in.png> <out.rgba16>
encode <width> <height> <in.rgba8> <out.png> [level 0..6] [auto|adaptive|none|sub|up|avg|paeth] [none|adam7]
reencode <in.png> <out.png> [level 0..6] [auto|adaptive|none|sub|up|avg|paeth] [none|adam7]
bench <iters> <in.png> [level 0..6] [auto|adaptive|none|sub|up|avg|paeth] [none|adam7]
```
