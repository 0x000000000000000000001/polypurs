#!/usr/bin/env node
// Bidirectional bit-exact interoperability & differential oracle:
// PureScript (purs JS) <-> Node.js zlib <-> /usr/bin/gzip <-> /opt/homebrew/bin/libdeflate-gzip/gunzip

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import crypto from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import zlib from "node:zlib";

import * as Codec from "../output/Codec.Deflate/index.js";
import * as Types from "../output/Codec.Deflate.Types/index.js";

const ROOT = path.resolve(path.dirname(new URL(import.meta.url).pathname), "..");
const HAS_LIBDEFLATE_GZIP = fs.existsSync("/opt/homebrew/bin/libdeflate-gzip");
const HAS_LIBDEFLATE_GUNZIP = fs.existsSync("/opt/homebrew/bin/libdeflate-gunzip");
const HAS_SYSTEM_GZIP = fs.existsSync("/usr/bin/gzip");

let passed = 0;
let failed = 0;

function sha256(buf) {
  return crypto.createHash("sha256").update(buf).digest("hex");
}

function toArr(buf) {
  const n = buf.length;
  const arr = new Array(n);
  for (let i = 0; i < n; i++) arr[i] = buf[i];
  return arr;
}

function toBuf(arr) {
  return Buffer.from(arr);
}

function unwrapRight(either, ctx) {
  if (either && either.value0 !== undefined && either.constructor && either.constructor.name === "Right") {
    return either.value0;
  }
  throw new Error(`Expected Right for ${ctx}, got Left: ${JSON.stringify(either)}`);
}

function isLeft(either) {
  return either && either.constructor && either.constructor.name === "Left";
}

function check(name, fn) {
  try {
    fn();
    passed++;
  } catch (err) {
    failed++;
    console.error(`FAIL [${name}]: ${err.message}`);
  }
}

function prngBuf(seed, len) {
  const out = Buffer.allocUnsafe(len);
  let x = seed | 0;
  if (x === 0) x = 0x12345678;
  for (let i = 0; i < len; i++) {
    x ^= x << 13;
    x ^= x >>> 17;
    x ^= x << 5;
    out[i] = x & 0xff;
  }
  return out;
}

function makeRichGzipWithHeaderFields(payloadBuf) {
  // Build valid RFC 1952 stream with FEXTRA + FNAME + FCOMMENT + FHCRC + raw deflate from Node zlib
  const raw = zlib.deflateRawSync(payloadBuf, { level: 6 });
  const header = Buffer.concat([
    Buffer.from([
      0x1f, 0x8b, 0x08,
      0x1f, // FTEXT | FHCRC | FEXTRA | FNAME | FCOMMENT
      0x11, 0x22, 0x33, 0x44, // MTIME
      0x02, // XFL
      0x03, // OS Unix
      0x06, 0x00, 0x50, 0x53, 0x02, 0x00, 0xde, 0xad, // FEXTRA (6 bytes)
    ]),
    Buffer.from("sample_corpus.purs\0", "latin1"),
    Buffer.from("created by interop oracle\0", "latin1"),
  ]);
  const hcrc = zlib.crc32(header) & 0xffff;
  const hcrcBuf = Buffer.alloc(2);
  hcrcBuf.writeUInt16LE(hcrc, 0);
  const trailer = Buffer.alloc(8);
  trailer.writeUInt32LE(zlib.crc32(payloadBuf) >>> 0, 0);
  trailer.writeUInt32LE(payloadBuf.length >>> 0, 4);
  return Buffer.concat([header, hcrcBuf, raw, trailer]);
}

// ---------------------------------------------------------------------------
// 1. Checksum parity vs Node zlib.crc32 (Node 22+)
// ---------------------------------------------------------------------------
check("crc32 parity vs Node zlib.crc32 on empty/ascii/binary/64KiB", () => {
  const samples = [
    Buffer.alloc(0),
    Buffer.from("123456789"),
    Buffer.from("The quick brown fox jumps over the lazy dog"),
    prngBuf(42, 65536),
  ];
  for (const buf of samples) {
    const expected = zlib.crc32(buf) | 0;
    const actual = Codec.crc32(toArr(buf)) | 0;
    assert.equal(actual, expected);
  }
});

// ---------------------------------------------------------------------------
// 2. Edge-case corpora: bidirectional PS <-> Node zlib <-> gzip <-> libdeflate
// ---------------------------------------------------------------------------
const edgeCases = [
  { name: "empty", buf: Buffer.alloc(0) },
  { name: "1byte-0x00", buf: Buffer.from([0]) },
  { name: "1byte-0xFF", buf: Buffer.from([255]) },
  { name: "2bytes", buf: Buffer.from([0x41, 0x42]) },
  { name: "short-ascii", buf: Buffer.from("Hello, RFC 1951/1950/1952 world!\n") },
  { name: "rle-dist1-10k", buf: Buffer.alloc(10000, 0x41) },
  { name: "overlap-dist2-8k", buf: Buffer.from("AB".repeat(4096)) },
  { name: "overlap-dist3-9k", buf: Buffer.from("XYZ".repeat(3000)) },
  { name: "overlap-dist5-10k", buf: Buffer.from("12345".repeat(2000)) },
  { name: "all-256-bytes", buf: Buffer.from(Array.from({ length: 256 }, (_, i) => i)) },
  { name: "incompressible-256", buf: prngBuf(101, 256) },
  { name: "incompressible-4k", buf: prngBuf(202, 4096) },
  { name: "boundary-32767", buf: Buffer.from("purescript-deflate-window-edge-".repeat(1200)).subarray(0, 32767) },
  { name: "boundary-32768", buf: Buffer.from("purescript-deflate-window-edge-".repeat(1200)).subarray(0, 32768) },
  { name: "boundary-32769", buf: Buffer.from("purescript-deflate-window-edge-".repeat(1200)).subarray(0, 32769) },
  { name: "boundary-65535", buf: prngBuf(303, 65535) },
  { name: "boundary-65536", buf: prngBuf(404, 65536) },
  { name: "boundary-65537", buf: prngBuf(505, 65537) },
  { name: "rle-70k-cross-64k", buf: Buffer.alloc(70000, 0x7a) },
];

for (const tc of edgeCases) {
  const arr = toArr(tc.buf);
  const expectedHash = sha256(tc.buf);

  // A. PS compress -> Node zlib decompress (levels 0, 1, 3, 6)
  for (const level of [0, 1, 3, 6]) {
    check(`PS->Node [${tc.name}] level=${level} raw/zlib/gzip`, () => {
      const rawPs = toBuf(Codec.deflateRaw(level)(arr));
      assert.equal(sha256(zlib.inflateRawSync(rawPs)), expectedHash);

      const zlibPs = toBuf(Codec.compressZlib(level)(arr));
      assert.equal(sha256(zlib.inflateSync(zlibPs)), expectedHash);

      const gzipPs = toBuf(Codec.compressGzip(level)(arr));
      assert.equal(sha256(zlib.gunzipSync(gzipPs)), expectedHash);
    });
  }

  // B. Explicit block modes (Stored, Fixed, Dynamic) -> Node zlib decompress
  for (const [modeName, modeVal] of [
    ["stored", Types.ForceStored.value],
    ["fixed", Types.ForceFixed.value],
    ["dynamic", Types.ForceDynamic.value],
  ]) {
    check(`PS(${modeName})->Node [${tc.name}]`, () => {
      const opts = { level: 6, blockMode: modeVal };
      const rawPs = toBuf(Codec.deflateRawWith(opts)(arr));
      assert.equal(sha256(zlib.inflateRawSync(rawPs)), expectedHash);
      const rawRound = toBuf(unwrapRight(Codec.inflateRaw(toArr(rawPs)), `${tc.name}/${modeName}`));
      assert.equal(sha256(rawRound), expectedHash);
    });
  }

  // C. Node zlib compress (levels 0, 1, 6, 9 + strategies) -> PS decompress
  for (const zopts of [
    { level: 0 },
    { level: 1 },
    { level: 6 },
    { level: 9 },
    { level: 6, strategy: zlib.constants.Z_HUFFMAN_ONLY },
    { level: 6, strategy: zlib.constants.Z_RLE },
    { level: 6, strategy: zlib.constants.Z_FIXED },
    { level: 6, strategy: zlib.constants.Z_FILTERED },
  ]) {
    const tag = `L${zopts.level}/S${zopts.strategy ?? 0}`;
    check(`Node(${tag})->PS [${tc.name}] raw/zlib/gzip`, () => {
      const rawZ = zlib.deflateRawSync(tc.buf, zopts);
      const rawOut = toBuf(unwrapRight(Codec.inflateRaw(toArr(rawZ)), `raw ${tc.name} ${tag}`));
      assert.equal(sha256(rawOut), expectedHash);

      const zlibZ = zlib.deflateSync(tc.buf, zopts);
      const zlibOut = toBuf(unwrapRight(Codec.decompressZlib(toArr(zlibZ)), `zlib ${tc.name} ${tag}`));
      assert.equal(sha256(zlibOut), expectedHash);

      const gzipZ = zlib.gzipSync(tc.buf, zopts);
      const gzipOut = toBuf(unwrapRight(Codec.decompressGzip(toArr(gzipZ)), `gzip ${tc.name} ${tag}`));
      assert.equal(sha256(gzipOut), expectedHash);
    });
  }
}

// ---------------------------------------------------------------------------
// 3. All 7 compression levels (0..6) on structured + mixed data
// ---------------------------------------------------------------------------
const mixedBuf = Buffer.concat([
  Buffer.from(JSON.stringify({ items: Array.from({ length: 200 }, (_, i) => ({ id: i, slug: `item-${i % 13}`, tags: ["deflate", "zlib", "gzip"] })) })),
  prngBuf(777, 4096),
  Buffer.alloc(4096, 0x33),
]);
const mixedArr = toArr(mixedBuf);
const mixedHash = sha256(mixedBuf);

for (let level = 0; level <= 6; level++) {
  check(`PS level=${level} bidirectional raw/zlib/gzip on mixed corpus`, () => {
    const rawPs = toBuf(Codec.deflateRaw(level)(mixedArr));
    const zlibPs = toBuf(Codec.compressZlib(level)(mixedArr));
    const gzipPs = toBuf(Codec.compressGzip(level)(mixedArr));
    assert.equal(sha256(zlib.inflateRawSync(rawPs)), mixedHash);
    assert.equal(sha256(zlib.inflateSync(zlibPs)), mixedHash);
    assert.equal(sha256(zlib.gunzipSync(gzipPs)), mixedHash);
    assert.equal(sha256(toBuf(unwrapRight(Codec.inflateRaw(toArr(rawPs)), `raw L${level}`))), mixedHash);
    assert.equal(sha256(toBuf(unwrapRight(Codec.decompressZlib(toArr(zlibPs)), `zlib L${level}`))), mixedHash);
    assert.equal(sha256(toBuf(unwrapRight(Codec.decompressGzip(toArr(gzipPs)), `gzip L${level}`))), mixedHash);
  });
}

// ---------------------------------------------------------------------------
// 4. Rich RFC 1952 gzip headers & concatenated multi-member gzip streams
// ---------------------------------------------------------------------------
check("RFC 1952 rich gzip header (FTEXT+FHCRC+FEXTRA+FNAME+FCOMMENT) PS & gzip/Node", () => {
  const payload = Buffer.from("PureScript RFC 1952 rich header conformance payload!\n".repeat(40));
  const richGz = makeRichGzipWithHeaderFields(payload);
  assert.equal(sha256(zlib.gunzipSync(richGz)), sha256(payload));
  const psOut = toBuf(unwrapRight(Codec.decompressGzip(toArr(richGz)), "richGz"));
  assert.equal(sha256(psOut), sha256(payload));
});

check("RFC 1952 concatenated multi-member gzip (Node + PS + gzip)", () => {
  const p1 = Buffer.from("member one: PureScript DEFLATE\n".repeat(20));
  const p2 = prngBuf(999, 1024);
  const p3 = Buffer.alloc(0);
  const p4 = Buffer.from("member four: final member\n".repeat(30));
  const combinedGz = Buffer.concat([
    zlib.gzipSync(p1, { level: 9 }),
    toBuf(Codec.compressGzip(0)(toArr(p2))),
    zlib.gzipSync(p3),
    toBuf(Codec.compressGzip(6)(toArr(p4))),
  ]);
  const expected = Buffer.concat([p1, p2, p3, p4]);
  assert.equal(sha256(zlib.gunzipSync(combinedGz)), sha256(expected));
  const psOut = toBuf(unwrapRight(Codec.decompressGzip(toArr(combinedGz)), "concatGz"));
  assert.equal(sha256(psOut), sha256(expected));
});

// ---------------------------------------------------------------------------
// 5. Real-world corpora + external /usr/bin/gzip & libdeflate-gzip/gunzip interop
// ---------------------------------------------------------------------------
const realCorpora = [];

const octopursReadme = "/Users/0x1/Documents/htdocs/octopurs/README.md";
if (fs.existsSync(octopursReadme)) {
  realCorpora.push({ name: "octopurs/README.md", buf: fs.readFileSync(octopursReadme) });
}

// Concatenate PureScript source files from this repo
const psSrcFiles = [
  "src/Codec/Deflate/Types.purs",
  "src/Codec/Deflate/Checksum.purs",
  "src/Codec/Deflate/Tables.purs",
  "src/Codec/Deflate/BitStream.purs",
  "src/Codec/Deflate/Huffman.purs",
  "src/Codec/Deflate/Inflate.purs",
  "src/Codec/Deflate/Deflate.purs",
  "src/Codec/Deflate/Zlib.purs",
  "src/Codec/Deflate/Gzip.purs",
];
realCorpora.push({
  name: "purs-deflate-sources",
  buf: Buffer.concat(psSrcFiles.map((f) => fs.readFileSync(path.join(ROOT, f)))),
});

// Real binary corpus: /usr/bin/gzip Mach-O binary
if (HAS_SYSTEM_GZIP) {
  realCorpora.push({ name: "binary-macho-gzip", buf: fs.readFileSync("/usr/bin/gzip") });
}

// Realistic JSON corpus (~200 KB)
const jsonObj = {
  service: "purs-deflate-oracle",
  version: "1.0.0",
  records: Array.from({ length: 1200 }, (_, i) => ({
    id: `rec_${String(i).padStart(6, "0")}`,
    kind: ["deflate", "zlib", "gzip", "huffman"][i % 4],
    level: i % 7,
    checksum: ((i * 2654435761) >>> 0).toString(16),
    payload: `line-${i % 37}-alpha-beta-gamma-delta`,
    active: (i & 1) === 0,
  })),
};
realCorpora.push({ name: "json-200kb", buf: Buffer.from(JSON.stringify(jsonObj, null, 2)) });

// Multi-MB corpus (2.1 MiB: repeated real markdown + JSON + binary + random slices)
const multiMbParts = [];
const readmeBuf = realCorpora[0].buf;
for (let i = 0; i < 25; i++) {
  multiMbParts.push(readmeBuf);
  multiMbParts.push(prngBuf(1000 + i, 16384));
  multiMbParts.push(Buffer.alloc(16384, (i * 17) & 0xff));
}
realCorpora.push({ name: "multi-mb-2.1MiB", buf: Buffer.concat(multiMbParts) });

for (const corpus of realCorpora) {
  const hash = sha256(corpus.buf);
  const arr = toArr(corpus.buf);

  check(`Real corpus [${corpus.name}] (${corpus.buf.length}B) PS->Node/gzip/libdeflate`, () => {
    const gzPs = toBuf(Codec.compressGzip(6)(arr));
    const zlibPs = toBuf(Codec.compressZlib(6)(arr));

    // Verify with Node zlib
    assert.equal(sha256(zlib.gunzipSync(gzPs)), hash);
    assert.equal(sha256(zlib.inflateSync(zlibPs)), hash);

    // Verify with PS own decoder
    const psOut = toBuf(unwrapRight(Codec.decompressGzip(toArr(gzPs)), `self ${corpus.name}`));
    assert.equal(sha256(psOut), hash);

    // Verify with system /usr/bin/gzip -dc
    if (HAS_SYSTEM_GZIP) {
      const sysOut = execFileSync("/usr/bin/gzip", ["-dc"], { input: gzPs, maxBuffer: 64 * 1024 * 1024 });
      assert.equal(sha256(sysOut), hash);
    }

    // Verify with native libdeflate-gunzip
    if (HAS_LIBDEFLATE_GUNZIP) {
      const libdOut = execFileSync("/opt/homebrew/bin/libdeflate-gunzip", ["-c"], { input: gzPs, maxBuffer: 64 * 1024 * 1024 });
      assert.equal(sha256(libdOut), hash);
    }

    const ratio = ((gzPs.length / Math.max(1, corpus.buf.length)) * 100).toFixed(1);
    const nodeGz = zlib.gzipSync(corpus.buf, { level: 6 });
    const nodeRatio = ((nodeGz.length / Math.max(1, corpus.buf.length)) * 100).toFixed(1);
    console.log(
      `  [corpus] ${corpus.name}: raw=${corpus.buf.length}B, purs-deflate(L6)=${gzPs.length}B (${ratio}%), node-zlib(L6)=${nodeGz.length}B (${nodeRatio}%)`
    );
  });

  check(`Real corpus [${corpus.name}] system gzip & libdeflate-gzip -> PS`, () => {
    if (HAS_SYSTEM_GZIP) {
      for (const flag of ["-1", "-6", "-9"]) {
        const sysGz = execFileSync("/usr/bin/gzip", [flag, "-c"], { input: corpus.buf, maxBuffer: 64 * 1024 * 1024 });
        const psOut = toBuf(unwrapRight(Codec.decompressGzip(toArr(sysGz)), `sysgzip ${flag} ${corpus.name}`));
        assert.equal(sha256(psOut), hash);
      }
    }
    if (HAS_LIBDEFLATE_GZIP) {
      for (const flag of ["-1", "-6", "-12"]) {
        const libdGz = execFileSync("/opt/homebrew/bin/libdeflate-gzip", [flag, "-c"], { input: corpus.buf, maxBuffer: 64 * 1024 * 1024 });
        const psOut = toBuf(unwrapRight(Codec.decompressGzip(toArr(libdGz)), `libdeflate ${flag} ${corpus.name}`));
        assert.equal(sha256(psOut), hash);
      }
    }
  });
}

// ---------------------------------------------------------------------------
// 6. Malformed & truncated stream fuzz/differential checks
// ---------------------------------------------------------------------------
check("Truncating valid raw/zlib/gzip streams at every prefix rejects cleanly", () => {
  const sample = Buffer.from("Truncate test payload! ".repeat(50));
  const rawC = toBuf(Codec.deflateRaw(6)(toArr(sample)));
  const zlibC = toBuf(Codec.compressZlib(6)(toArr(sample)));
  const gzC = toBuf(Codec.compressGzip(6)(toArr(sample)));

  for (let cut = 0; cut < rawC.length; cut++) {
    assert.ok(isLeft(Codec.inflateRaw(toArr(rawC.subarray(0, cut)))), `raw cut=${cut} must fail`);
  }
  for (let cut = 0; cut < zlibC.length; cut++) {
    assert.ok(isLeft(Codec.decompressZlib(toArr(zlibC.subarray(0, cut)))), `zlib cut=${cut} must fail`);
  }
  for (let cut = 0; cut < gzC.length; cut++) {
    assert.ok(isLeft(Codec.decompressGzip(toArr(gzC.subarray(0, cut)))), `gzip cut=${cut} must fail`);
  }
});

check("Bit-flipping zlib and gzip streams always either rejects or catches checksum", () => {
  const sample = Buffer.from("Bit flip integrity test! ".repeat(60));
  const zlibC = toBuf(Codec.compressZlib(6)(toArr(sample)));
  const gzC = toBuf(Codec.compressGzip(6)(toArr(sample)));

  for (let i = 0; i < zlibC.length; i++) {
    const mutated = Buffer.from(zlibC);
    mutated[i] ^= 0x01;
    const res = Codec.decompressZlib(toArr(mutated));
    assert.ok(isLeft(res), `zlib bit-flip at byte ${i} must fail`);
  }
  for (let i = 0; i < gzC.length; i++) {
    // Skip MTIME (bytes 4..7), XFL (byte 8), OS (byte 9) which are metadata not covered without FHCRC
    if (i >= 4 && i <= 9) continue;
    const mutated = Buffer.from(gzC);
    // Byte 3 bit 0 is FTEXT (legal hint bit); flip bit 1 (FHCRC) / bit 5 (reserved) on byte 3
    mutated[i] ^= i === 3 ? 0x20 : 0x01;
    const res = Codec.decompressGzip(toArr(mutated));
    assert.ok(isLeft(res), `gzip bit-flip at byte ${i} must fail`);
  }
});

// ---------------------------------------------------------------------------
// 7. RFC 1951 HDIST=31/32 (libdeflate parity) & public API bounds
// ---------------------------------------------------------------------------
check("inflateRawFrom rejects negative and past-end startOffset cleanly", () => {
  assert.ok(isLeft(Codec.inflateRawFrom([3, 0])(-1)));
  assert.ok(isLeft(Codec.inflateRawFrom([3, 0])(3)));
  assert.ok(isLeft(Codec.inflateRawFrom([3, 0])(2)));
  const ok = unwrapRight(Codec.inflateRawFrom([99, 88, 3, 0, 77])(2), "inflateRawFrom valid offset");
  assert.equal(ok.bytes.length, 0);
  assert.equal(ok.nextOffset, 4);
});

check("RFC 1951 HDIST=31/32 dynamic header parity vs libdeflate-gunzip", () => {
  function makeDynHdistGzip(hdist) {
    let bits = 0, cnt = 0;
    const rawOut = [];
    const wb = (v, n) => {
      bits |= (v & ((1 << n) - 1)) << cnt;
      cnt += n;
      while (cnt >= 8) { rawOut.push(bits & 255); bits >>>= 8; cnt -= 8; }
    };
    wb(1, 1); wb(2, 2); // BFINAL=1, BTYPE=2
    wb(0, 5); // HLIT=257
    wb(hdist - 1, 5); // HDIST=31 or 32
    // Precode: len(1)=1, len(0)=2, len(18)=2 -> hclen=18
    const cl = new Array(19).fill(0);
    cl[1] = 1; cl[0] = 2; cl[18] = 2;
    wb(18 - 4, 4);
    const order = [16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15];
    for (let i = 0; i < 18; i++) wb(cl[order[i]], 3);
    const encCl = { 1: [0, 1], 0: [1, 2], 18: [3, 2] };
    // LitLen: 0..64=0 (65), 65=1, 66..255=0 (190=138+52), 256=1
    wb(...encCl[18]); wb(65 - 11, 7);
    wb(...encCl[1]);
    wb(...encCl[18]); wb(138 - 11, 7);
    wb(...encCl[18]); wb(52 - 11, 7);
    wb(...encCl[1]);
    for (let i = 0; i < hdist; i++) wb(...encCl[0]);
    // Payload: literal 65 (code 0), EOB 256 (code 1)
    wb(0, 1); wb(1, 1);
    if (cnt > 0) rawOut.push(bits & 255);
    const raw = Buffer.from(rawOut);
    const payload = Buffer.from([65]);
    const hdr = Buffer.from([0x1f, 0x8b, 0x08, 0x00, 0, 0, 0, 0, 0, 255]);
    const trl = Buffer.alloc(8);
    trl.writeUInt32LE(zlib.crc32(payload) >>> 0, 0);
    trl.writeUInt32LE(payload.length >>> 0, 4);
    return { raw, gz: Buffer.concat([hdr, raw, trl]), payload };
  }

  for (const hdist of [31, 32]) {
    const { raw, gz, payload } = makeDynHdistGzip(hdist);
    const psRaw = toBuf(unwrapRight(Codec.inflateRaw(toArr(raw)), `HDIST=${hdist} raw`));
    assert.equal(sha256(psRaw), sha256(payload));
    const psGz = toBuf(unwrapRight(Codec.decompressGzip(toArr(gz)), `HDIST=${hdist} gzip`));
    assert.equal(sha256(psGz), sha256(payload));
    if (HAS_LIBDEFLATE_GUNZIP) {
      const libdOut = execFileSync("/opt/homebrew/bin/libdeflate-gunzip", ["-c"], { input: gz });
      assert.equal(sha256(libdOut), sha256(payload));
    }
  }
});

console.log(`INTEROP_PASS=${passed} INTEROP_FAIL=${failed}`);
if (failed > 0) {
  process.exit(1);
}
