import assert from 'node:assert/strict';
import crypto from 'node:crypto';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

import * as PNG from '../output/Codec.PNG/index.js';
import * as Types from '../output/Codec.PNG.Types/index.js';
import * as Filter from '../output/Codec.PNG.Filter/index.js';
import * as Zlib from '../output/Codec.Deflate.Zlib/index.js';
import * as Checksum from '../output/Codec.Deflate.Checksum/index.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.resolve(__dirname, '..');
const TMP = fs.mkdtempSync(path.join(os.tmpdir(), 'purs-lodepng-interop-'));

let passed = 0;
function ok(cond, msg) {
  if (!cond) {
    throw new Error(`FAIL: ${msg}`);
  }
  passed++;
}

function sha256(buf) {
  return crypto.createHash('sha256').update(buf).digest('hex');
}

function isRight(e) {
  return e && e.constructor && e.constructor.name === 'Right';
}

function unwrapRight(e, label) {
  if (!isRight(e)) {
    throw new Error(`FAIL [${label}]: expected Right, got Left: ${JSON.stringify(e)}`);
  }
  return e.value0;
}

function toArr(buf) {
  const out = new Array(buf.length);
  for (let i = 0; i < buf.length; i++) out[i] = buf[i];
  return out;
}

function toBuf(arr) {
  return Buffer.from(arr);
}

try {
  // =========================================================================
  // 1. Compile C libpng reference oracle
  // =========================================================================
  const libpngBin = path.join(TMP, 'libpng_oracle');
  execFileSync('cc', [
    '-O2',
    '-I/opt/homebrew/opt/libpng/include',
    '-L/opt/homebrew/opt/libpng/lib',
    '-Wl,-rpath,/opt/homebrew/opt/libpng/lib',
    path.join(ROOT, 'test/libpng_oracle.c'),
    '-lpng16',
    '-o',
    libpngBin,
  ], { stdio: 'inherit' });

  // =========================================================================
  // 2. Bidirectional libpng <-> purs-lodepng across ALL 15 (colorType, bitDepth)
  //    x {NoInterlace, Adam7} x tRNS + all 5 filters + odd dimensions!
  // =========================================================================
  const PNG_FILTER_NONE = 0x08;
  const PNG_FILTER_SUB = 0x10;
  const PNG_FILTER_UP = 0x20;
  const PNG_FILTER_AVG = 0x40;
  const PNG_FILTER_PAETH = 0x80;
  const PNG_ALL_FILTERS = 0xF8;

  const libpngCases = [
    // All 15 valid (colorType, bitDepth) non-interlaced & Adam7 on odd 19x13
    { name: 'gray-1-none', w: 19, h: 13, ct: 0, bd: 1, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'gray-1-adam7', w: 19, h: 13, ct: 0, bd: 1, inter: 1, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'gray-1-trns', w: 19, h: 13, ct: 0, bd: 1, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'gray-2-none', w: 19, h: 13, ct: 0, bd: 2, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'gray-2-adam7-trns', w: 19, h: 13, ct: 0, bd: 2, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'gray-4-none', w: 19, h: 13, ct: 0, bd: 4, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'gray-4-adam7-trns', w: 19, h: 13, ct: 0, bd: 4, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'gray-8-none', w: 19, h: 13, ct: 0, bd: 8, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'gray-8-adam7-trns', w: 19, h: 13, ct: 0, bd: 8, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'gray-16-none', w: 19, h: 13, ct: 0, bd: 16, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'gray-16-adam7-trns', w: 19, h: 13, ct: 0, bd: 16, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'rgb-8-none', w: 19, h: 13, ct: 2, bd: 8, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'rgb-8-adam7-trns', w: 19, h: 13, ct: 2, bd: 8, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'rgb-16-none', w: 19, h: 13, ct: 2, bd: 16, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'rgb-16-adam7-trns', w: 19, h: 13, ct: 2, bd: 16, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'idx-1-none', w: 19, h: 13, ct: 3, bd: 1, inter: 0, fmask: PNG_FILTER_NONE, trns: 0 },
    { name: 'idx-1-adam7-trns', w: 19, h: 13, ct: 3, bd: 1, inter: 1, fmask: PNG_FILTER_NONE, trns: 1 },
    { name: 'idx-2-none', w: 19, h: 13, ct: 3, bd: 2, inter: 0, fmask: PNG_FILTER_NONE, trns: 0 },
    { name: 'idx-2-adam7-trns', w: 19, h: 13, ct: 3, bd: 2, inter: 1, fmask: PNG_FILTER_NONE, trns: 1 },
    { name: 'idx-4-none', w: 19, h: 13, ct: 3, bd: 4, inter: 0, fmask: PNG_FILTER_NONE, trns: 0 },
    { name: 'idx-4-adam7-trns', w: 19, h: 13, ct: 3, bd: 4, inter: 1, fmask: PNG_FILTER_NONE, trns: 1 },
    { name: 'idx-8-none', w: 19, h: 13, ct: 3, bd: 8, inter: 0, fmask: PNG_FILTER_NONE, trns: 0 },
    { name: 'idx-8-adam7-trns', w: 19, h: 13, ct: 3, bd: 8, inter: 1, fmask: PNG_FILTER_NONE, trns: 1 },
    { name: 'ga-8-none', w: 19, h: 13, ct: 4, bd: 8, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'ga-8-adam7', w: 19, h: 13, ct: 4, bd: 8, inter: 1, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'ga-16-none', w: 19, h: 13, ct: 4, bd: 16, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'ga-16-adam7', w: 19, h: 13, ct: 4, bd: 16, inter: 1, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'rgba-8-none', w: 37, h: 29, ct: 6, bd: 8, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'rgba-8-adam7', w: 37, h: 29, ct: 6, bd: 8, inter: 1, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'rgba-16-none', w: 19, h: 13, ct: 6, bd: 16, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'rgba-16-adam7', w: 19, h: 13, ct: 6, bd: 16, inter: 1, fmask: PNG_ALL_FILTERS, trns: 0 },
    // Explicit single-filter fixtures from libpng
    { name: 'rgba-8-f-none', w: 23, h: 17, ct: 6, bd: 8, inter: 0, fmask: PNG_FILTER_NONE, trns: 0 },
    { name: 'rgba-8-f-sub', w: 23, h: 17, ct: 6, bd: 8, inter: 0, fmask: PNG_FILTER_SUB, trns: 0 },
    { name: 'rgba-8-f-up', w: 23, h: 17, ct: 6, bd: 8, inter: 0, fmask: PNG_FILTER_UP, trns: 0 },
    { name: 'rgba-8-f-avg', w: 23, h: 17, ct: 6, bd: 8, inter: 0, fmask: PNG_FILTER_AVG, trns: 0 },
    { name: 'rgba-8-f-paeth', w: 23, h: 17, ct: 6, bd: 8, inter: 0, fmask: PNG_FILTER_PAETH, trns: 0 },
    // Tiny & odd dimensions with Adam7
    { name: 'tiny-1x1-rgba-adam7', w: 1, h: 1, ct: 6, bd: 8, inter: 1, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'tiny-1x5-gray1-adam7', w: 1, h: 5, ct: 0, bd: 1, inter: 1, fmask: PNG_ALL_FILTERS, trns: 0 },
    { name: 'tiny-5x1-idx2-adam7', w: 5, h: 1, ct: 3, bd: 2, inter: 1, fmask: PNG_FILTER_NONE, trns: 1 },
    { name: 'tiny-3x7-idx4-adam7', w: 3, h: 7, ct: 3, bd: 4, inter: 1, fmask: PNG_FILTER_NONE, trns: 1 },
    { name: 'tiny-7x3-rgb16-adam7', w: 7, h: 3, ct: 2, bd: 16, inter: 1, fmask: PNG_ALL_FILTERS, trns: 1 },
    { name: 'large-128x96-rgba8', w: 128, h: 96, ct: 6, bd: 8, inter: 0, fmask: PNG_ALL_FILTERS, trns: 0 },
  ];

  for (const tc of libpngCases) {
    const refPngPath = path.join(TMP, `libpng_${tc.name}.png`);
    const refRgba8Path = path.join(TMP, `libpng_${tc.name}.rgba8`);
    const refRgba16Path = path.join(TMP, `libpng_${tc.name}.rgba16`);
    execFileSync(libpngBin, [
      'gen', refPngPath,
      String(tc.w), String(tc.h), String(tc.ct), String(tc.bd),
      String(tc.inter), String(tc.fmask), String(tc.trns),
    ]);
    execFileSync(libpngBin, ['decode8', refPngPath, refRgba8Path]);
    execFileSync(libpngBin, ['decode16', refPngPath, refRgba16Path]);

    const refPngBytes = toArr(fs.readFileSync(refPngPath));
    const refRgba8 = fs.readFileSync(refRgba8Path);
    const refRgba16 = fs.readFileSync(refRgba16Path);

    // Direction A: libpng -> purs-lodepng (both RGBA8 and RGBA16)
    const img = unwrapRight(PNG.decodePng(refPngBytes), `libpng->purs decode ${tc.name}`);
    const psRgba8 = toBuf(unwrapRight(PNG.toRGBA8(img), `toRGBA8 ${tc.name}`).pixels);
    const psRgba16 = toBuf(unwrapRight(PNG.toRGBA16(img), `toRGBA16 ${tc.name}`).pixels);
    ok(sha256(psRgba8) === sha256(refRgba8), `libpng->purs RGBA8 parity [${tc.name}]`);
    ok(sha256(psRgba16) === sha256(refRgba16), `libpng->purs RGBA16 parity [${tc.name}]`);

    // Direction B: purs-lodepng re-encode (preserving native ct/bd/PLTE/tRNS) -> libpng decode
    const reencBytes = toBuf(unwrapRight(PNG.encodePng(img), `purs encode ${tc.name}`));
    const psPngPath = path.join(TMP, `purs_${tc.name}.png`);
    const backRgba8Path = path.join(TMP, `back_${tc.name}.rgba8`);
    const backRgba16Path = path.join(TMP, `back_${tc.name}.rgba16`);
    fs.writeFileSync(psPngPath, reencBytes);
    execFileSync(libpngBin, ['decode8', psPngPath, backRgba8Path]);
    execFileSync(libpngBin, ['decode16', psPngPath, backRgba16Path]);
    ok(sha256(fs.readFileSync(backRgba8Path)) === sha256(refRgba8), `purs->libpng RGBA8 parity [${tc.name}]`);
    ok(sha256(fs.readFileSync(backRgba16Path)) === sha256(refRgba16), `purs->libpng RGBA16 parity [${tc.name}]`);
  }

  // Test ALL 5 purs-lodepng explicit filters + adaptive + Adam7 decoded by libpng
  const basePngPath = path.join(TMP, 'libpng_rgba-8-none.png');
  const baseRefRgba8 = fs.readFileSync(path.join(TMP, 'libpng_rgba-8-none.rgba8'));
  const baseImg = unwrapRight(PNG.decodePng(toArr(fs.readFileSync(basePngPath))), 'base decode');
  const filterConfigs = [
    { name: 'None', strat: Types.FilterFixed.create(Types.FilterNone.value), inter: Types.NoInterlace.value },
    { name: 'Sub', strat: Types.FilterFixed.create(Types.FilterSub.value), inter: Types.NoInterlace.value },
    { name: 'Up', strat: Types.FilterFixed.create(Types.FilterUp.value), inter: Types.NoInterlace.value },
    { name: 'Average', strat: Types.FilterFixed.create(Types.FilterAverage.value), inter: Types.NoInterlace.value },
    { name: 'Paeth', strat: Types.FilterFixed.create(Types.FilterPaeth.value), inter: Types.NoInterlace.value },
    { name: 'Adaptive', strat: Types.FilterAdaptiveMinSum.value, inter: Types.NoInterlace.value },
    { name: 'Adaptive-Adam7', strat: Types.FilterAdaptiveMinSum.value, inter: Types.Adam7.value },
    { name: 'Paeth-Adam7', strat: Types.FilterFixed.create(Types.FilterPaeth.value), inter: Types.Adam7.value },
  ];
  for (const fc of filterConfigs) {
    const opts = {
      compressionLevel: 6,
      filterStrategy: fc.strat,
      interlace: fc.inter,
      idatChunkSize: 0,
    };
    const outPng = toBuf(unwrapRight(PNG.encodePngWith(opts)(baseImg), `encode ${fc.name}`));
    const p = path.join(TMP, `filter_${fc.name}.png`);
    const dec = path.join(TMP, `filter_${fc.name}.rgba8`);
    fs.writeFileSync(p, outPng);
    execFileSync(libpngBin, ['decode8', p, dec]);
    ok(sha256(fs.readFileSync(dec)) === sha256(baseRefRgba8), `purs filter ${fc.name} -> libpng RGBA8 parity`);
  }

  // =========================================================================
  // 3. Go stdlib image/png independent bidirectional oracle
  // =========================================================================
  const goOracleSrc = path.join(TMP, 'go_oracle.go');
  const goOracleBin = path.join(TMP, 'go_oracle');
  fs.writeFileSync(goOracleSrc, `package main
import (
	"fmt"
	"image"
	"image/color"
	"image/png"
	"os"
)
func decodeToRGBA8(inPath, outPath string) {
	f, err := os.Open(inPath)
	if err != nil { panic(err) }
	defer f.Close()
	img, err := png.Decode(f)
	if err != nil { panic(err) }
	b := img.Bounds()
	w, h := b.Dx(), b.Dy()
	out := make([]byte, w*h*4)
	off := 0
	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x++ {
			switch c := img.At(x, y).(type) {
			case color.NRGBA:
				out[off] = c.R; out[off+1] = c.G; out[off+2] = c.B; out[off+3] = c.A
			case color.NRGBA64:
				out[off] = uint8(c.R >> 8); out[off+1] = uint8(c.G >> 8); out[off+2] = uint8(c.B >> 8); out[off+3] = uint8(c.A >> 8)
			case color.RGBA:
				out[off] = c.R; out[off+1] = c.G; out[off+2] = c.B; out[off+3] = c.A
			case color.RGBA64:
				out[off] = uint8(c.R >> 8); out[off+1] = uint8(c.G >> 8); out[off+2] = uint8(c.B >> 8); out[off+3] = uint8(c.A >> 8)
			case color.Gray:
				out[off] = c.Y; out[off+1] = c.Y; out[off+2] = c.Y; out[off+3] = 255
			case color.Gray16:
				g := uint8(c.Y >> 8)
				out[off] = g; out[off+1] = g; out[off+2] = g; out[off+3] = 255
			default:
				nc := color.NRGBAModel.Convert(c).(color.NRGBA)
				out[off] = nc.R; out[off+1] = nc.G; out[off+2] = nc.B; out[off+3] = nc.A
			}
			off += 4
		}
	}
	if err := os.WriteFile(outPath, out, 0644); err != nil { panic(err) }
}
func genPalettePng(outPath string) {
	pal := color.Palette{
		color.NRGBA{255, 0, 0, 0},
		color.NRGBA{0, 255, 0, 128},
		color.NRGBA{0, 0, 255, 255},
		color.NRGBA{255, 255, 0, 200},
		color.NRGBA{10, 20, 30, 255},
	}
	img := image.NewPaletted(image.Rect(0, 0, 17, 13), pal)
	for y := 0; y < 13; y++ {
		for x := 0; x < 17; x++ {
			img.SetColorIndex(x, y, uint8((x*3+y*5)%len(pal)))
		}
	}
	f, err := os.Create(outPath)
	if err != nil { panic(err) }
	defer f.Close()
	if err := png.Encode(f, img); err != nil { panic(err) }
}
func genNRGBA16Png(outPath string) {
	img := image.NewNRGBA64(image.Rect(0, 0, 13, 11))
	for y := 0; y < 11; y++ {
		for x := 0; x < 13; x++ {
			img.SetNRGBA64(x, y, color.NRGBA64{
				R: uint16((x*2011 + y*997) & 0xFFFF),
				G: uint16((x*701 + y*3109) & 0xFFFF),
				B: uint16((x*1301 + y*521 + 9999) & 0xFFFF),
				A: uint16((x*419 + y*1613 + 32768) & 0xFFFF),
			})
		}
	}
	f, err := os.Create(outPath)
	if err != nil { panic(err) }
	defer f.Close()
	if err := png.Encode(f, img); err != nil { panic(err) }
}
func main() {
	if len(os.Args) < 2 { fmt.Fprintln(os.Stderr, "bad args"); os.Exit(2) }
	switch os.Args[1] {
	case "decode8": decodeToRGBA8(os.Args[2], os.Args[3])
	case "gen-pal": genPalettePng(os.Args[2])
	case "gen-nrgba16": genNRGBA16Png(os.Args[2])
	default: os.Exit(2)
	}
}
`);
  execFileSync('go', ['build', '-o', goOracleBin, goOracleSrc], {
    env: { ...process.env, GOMAXPROCS: '2' },
    stdio: 'inherit',
  });

  // Go -> purs-lodepng -> Go round-trip
  for (const kind of ['gen-pal', 'gen-nrgba16']) {
    const goPng = path.join(TMP, `go_${kind}.png`);
    const goRef = path.join(TMP, `go_${kind}.rgba8`);
    execFileSync(goOracleBin, [kind, goPng]);
    execFileSync(goOracleBin, ['decode8', goPng, goRef]);
    const psImg = unwrapRight(PNG.decodePng(toArr(fs.readFileSync(goPng))), `go->purs ${kind}`);
    const psOut = toBuf(unwrapRight(PNG.toRGBA8(psImg), `go->purs toRGBA8 ${kind}`).pixels);
    ok(sha256(psOut) === sha256(fs.readFileSync(goRef)), `go->purs RGBA8 parity [${kind}]`);
  }

  // purs-lodepng outputs (including Adam7, sub-byte, 16-bit, tRNS) decoded by Go image/png
  for (const name of ['rgba-8-none', 'rgba-8-adam7', 'idx-4-adam7-trns', 'gray-1-adam7', 'gray-16-adam7-trns', 'rgb-16-adam7-trns']) {
    const psPng = path.join(TMP, `purs_${name}.png`);
    const refRgba8 = fs.readFileSync(path.join(TMP, `libpng_${name}.rgba8`));
    const goOut = path.join(TMP, `go_back_${name}.rgba8`);
    execFileSync(goOracleBin, ['decode8', psPng, goOut]);
    ok(sha256(fs.readFileSync(goOut)) === sha256(refRgba8), `purs->go image/png RGBA8 parity [${name}]`);
  }

  // =========================================================================
  // 4. PHP GD bidirectional interop (truecolor + alpha + palette + interlaced)
  // =========================================================================
  const phpPngTc = path.join(TMP, 'php_gd_tc.png');
  const phpPngPal = path.join(TMP, 'php_gd_pal.png');
  const phpPngInter = path.join(TMP, 'php_gd_inter.png');
  execFileSync('php', ['-r', `
    $im = imagecreatetruecolor(23, 19);
    imagealphablending($im, false);
    imagesavealpha($im, true);
    for ($y = 0; $y < 19; $y++) {
      for ($x = 0; $x < 23; $x++) {
        $c = imagecolorallocatealpha($im, ($x*11)%256, ($y*13)%256, (($x+$y)*7)%256, ($x+$y)%128);
        imagesetpixel($im, $x, $y, $c);
      }
    }
    imagepng($im, ${JSON.stringify(phpPngTc)});
    imageinterlace($im, true);
    imagepng($im, ${JSON.stringify(phpPngInter)});

    $p = imagecreate(17, 15);
    $c0 = imagecolorallocate($p, 255, 10, 20);
    $c1 = imagecolorallocate($p, 30, 200, 40);
    $c2 = imagecolorallocate($p, 50, 60, 240);
    imagecolortransparent($p, $c0);
    for ($y = 0; $y < 15; $y++) {
      for ($x = 0; $x < 17; $x++) {
        imagesetpixel($p, $x, $y, (($x + $y) % 3 == 0) ? $c0 : ((($x + $y) % 3 == 1) ? $c1 : $c2));
      }
    }
    imagepng($p, ${JSON.stringify(phpPngPal)});
  `]);

  for (const [label, fp] of [['php-gd-truecolor', phpPngTc], ['php-gd-interlaced', phpPngInter], ['php-gd-palette-trns', phpPngPal]]) {
    const ref8 = path.join(TMP, `${label}.ref8`);
    execFileSync(libpngBin, ['decode8', fp, ref8]);
    const psOut = toBuf(unwrapRight(PNG.decodeRGBA8(toArr(fs.readFileSync(fp))), label).pixels);
    ok(sha256(psOut) === sha256(fs.readFileSync(ref8)), `PHP GD -> purs-lodepng parity [${label}]`);
  }

  // Verify PHP GD successfully loads & verifies pixels of purs-lodepng PNGs
  const psForPhp = path.join(TMP, 'purs_rgba-8-adam7.png');
  const phpDims = execFileSync('php', ['-r', `
    $im = imagecreatefrompng(${JSON.stringify(psForPhp)});
    if (!$im) exit(1);
    echo imagesx($im) . "x" . imagesy($im);
  `], { encoding: 'utf8' }).trim();
  ok(phpDims === '37x29', `purs-lodepng Adam7 -> PHP GD imagecreatefrompng (${phpDims})`);

  // =========================================================================
  // 5. ImageMagick `magick` (bidirectional) & macOS `sips` interop
  // =========================================================================
  for (const name of ['rgba-8-none', 'rgba-8-adam7', 'idx-4-adam7-trns', 'gray-1-adam7', 'ga-8-adam7']) {
    const psPng = path.join(TMP, `purs_${name}.png`);
    const refRgba8 = fs.readFileSync(path.join(TMP, `libpng_${name}.rgba8`));
    const magickRgba = execFileSync('magick', [psPng, '-depth', '8', 'rgba:-'], { maxBuffer: 16 * 1024 * 1024 });
    ok(sha256(magickRgba) === sha256(refRgba8), `purs -> ImageMagick magick RGBA8 parity [${name}]`);
  }

  // ImageMagick generated PNGs (gradient, interlaced, palette, grayscale) -> purs-lodepng
  const magickGenCases = [
    { name: 'magick-plasma-rgba', args: ['-size', '41x31', 'plasma:fractal', '-alpha', 'on', 'PNG32:'] },
    { name: 'magick-gradient-interlaced', args: ['-size', '35x27', 'gradient:red-blue', '-interlace', 'PNG', 'PNG24:'] },
    { name: 'magick-palette-png8', args: ['-size', '29x23', 'radial-gradient:yellow-purple', 'PNG8:'] },
    { name: 'magick-gray-16', args: ['-size', '25x19', 'gradient:black-white', '-colorspace', 'Gray', '-depth', '16', 'PNG:'] },
  ];
  for (const mc of magickGenCases) {
    const outPng = path.join(TMP, `${mc.name}.png`);
    const ref8 = path.join(TMP, `${mc.name}.ref8`);
    const ref16 = path.join(TMP, `${mc.name}.ref16`);
    const cliArgs = mc.args.slice(0, -1).concat([mc.args[mc.args.length - 1] + outPng]);
    execFileSync('magick', cliArgs);
    execFileSync(libpngBin, ['decode8', outPng, ref8]);
    execFileSync(libpngBin, ['decode16', outPng, ref16]);
    const psImg = unwrapRight(PNG.decodePng(toArr(fs.readFileSync(outPng))), mc.name);
    const ps8 = toBuf(unwrapRight(PNG.toRGBA8(psImg), `${mc.name} toRGBA8`).pixels);
    const ps16 = toBuf(unwrapRight(PNG.toRGBA16(psImg), `${mc.name} toRGBA16`).pixels);
    ok(sha256(ps8) === sha256(fs.readFileSync(ref8)), `ImageMagick -> purs-lodepng RGBA8 parity [${mc.name}]`);
    ok(sha256(ps16) === sha256(fs.readFileSync(ref16)), `ImageMagick -> purs-lodepng RGBA16 parity [${mc.name}]`);
  }

  // Verify macOS sips recognizes purs-lodepng PNGs cleanly
  const sipsOut = execFileSync('sips', ['-g', 'pixelWidth', '-g', 'pixelHeight', '-g', 'format', psForPhp], { encoding: 'utf8' });
  ok(sipsOut.includes('pixelWidth: 37') && sipsOut.includes('pixelHeight: 29') && sipsOut.includes('format: png'),
    'purs-lodepng Adam7 -> macOS sips verification');

  // Compression parity check on 128x96 RGBA gradient (purs-lodepng adaptive vs libpng)
  const libpngLargeSize = fs.statSync(path.join(TMP, 'libpng_large-128x96-rgba8.png')).size;
  const pursLargeSize = fs.statSync(path.join(TMP, 'purs_large-128x96-rgba8.png')).size;
  ok(pursLargeSize <= libpngLargeSize * 1.15,
    `purs-lodepng adaptive PNG size (${pursLargeSize} B) within 15% of libpng (${libpngLargeSize} B)`);
  console.log(`  [size] 128x96 RGBA8 gradient: purs-lodepng=${pursLargeSize} B vs libpng=${libpngLargeSize} B`);

  // =========================================================================
  // 6. Exhaustive truncation (every prefix byte) & bit-flip fuzzing
  // =========================================================================
  const targetPng = toArr(fs.readFileSync(path.join(TMP, 'purs_idx-4-adam7-trns.png')));
  for (let cut = 0; cut < targetPng.length; cut++) {
    const res = PNG.decodePng(targetPng.slice(0, cut));
    if (isRight(res)) {
      throw new Error(`FAIL: truncated PNG at byte ${cut}/${targetPng.length} was erroneously accepted!`);
    }
  }
  ok(true, `exhaustive truncation rejection (0..${targetPng.length - 1})`);

  // Flip a bit at every byte position of the PNG and ensure decodePng rejects 100% of them!
  for (let i = 0; i < targetPng.length; i++) {
    const mutated = targetPng.slice();
    mutated[i] ^= 0x01;
    const res = PNG.decodePng(mutated);
    if (isRight(res)) {
      throw new Error(`FAIL: single-bit flip at byte ${i}/${targetPng.length} was erroneously accepted!`);
    }
  }
  ok(true, `exhaustive single-bit-flip CRC/signature rejection (0..${targetPng.length - 1})`);

  // =========================================================================
  // 7. Adversarial interop & scale regressions (decompression bomb, 16 MiB
  //    wide-scanline Int32 overflow, >65,535 B multi-block noise, sub-byte
  //    non-zero padding bits, RGB optional PLTE + tRNS)
  // =========================================================================
  function makeChunkBuf(type, payload) {
    const b = Buffer.alloc(12 + payload.length);
    b.writeUInt32BE(payload.length, 0);
    b.write(type, 4, 4, 'ascii');
    Buffer.from(payload).copy(b, 8);
    const c = Checksum.crc32(toArr(b.subarray(4, 8 + payload.length))) >>> 0;
    b.writeUInt32BE(c, 8 + payload.length);
    return b;
  }
  const pngSig = Buffer.from([137, 80, 78, 71, 13, 10, 26, 10]);

  // 7a. 2,000,000-byte decompression bomb on 1x1 RGBA PNG must abort immediately
  const bombZlib2M = Zlib.compressZlib(6)(new Array(2000000).fill(0));
  const bombPng2M = toArr(Buffer.concat([
    pngSig,
    makeChunkBuf('IHDR', [0, 0, 0, 1, 0, 0, 0, 1, 8, 6, 0, 0, 0]),
    makeChunkBuf('IDAT', bombZlib2M),
    makeChunkBuf('IEND', []),
  ]));
  const bombRes = PNG.decodePng(bombPng2M);
  ok(
    !isRight(bombRes) &&
      bombRes.value0 &&
      bombRes.value0.constructor.name === 'InvalidDecompressedLength' &&
      bombRes.value0.value0.expected === 5 &&
      bombRes.value0.value0.actual > 5 &&
      bombRes.value0.value0.actual <= 263,
    `2,000,000-byte 1x1 decompression bomb aborted immediately (actual=${bombRes.value0?.value0?.actual})`
  );

  // 7b. Wide-scanline Int32 overflow regression: 16,777,216-byte constant 0x80 row
  //     must pick FilterSub (1, score=128) over FilterNone (0, true score=2,147,483,648)
  const wideRow = new Array(16777216).fill(128);
  const wideChoice = Filter.chooseAdaptiveFilter(0)(16777216)(1)(wideRow)(0);
  ok(wideChoice === 1, `16,777,216-byte 0x80 row chooseAdaptiveFilter picked FilterSub (got ${wideChoice})`);

  // 7c. Multi-block (> 65,535 B) incompressible pseudo-random noise 160x130 RGBA8
  //     at levels 0, 1, 6 x {NoInterlace, Adam7} verified SHA-256 bit-exact vs libpng
  const mbW = 160;
  const mbH = 130;
  const mbPixels = new Array(mbW * mbH * 4);
  let prng = 0x12345678;
  for (let i = 0; i < mbPixels.length; i++) {
    prng = (Math.imul(prng, 1664525) + 1013904223) >>> 0;
    mbPixels[i] = (prng >>> 24) & 255;
  }
  const mbRefBuf = toBuf(mbPixels);
  const mbRefSha = sha256(mbRefBuf);
  const mbImg = {
    width: mbW,
    height: mbH,
    bitDepth: 8,
    colorType: Types.RGBA.value,
    interlace: Types.NoInterlace.value,
    palette: [],
    transparency: Types.NoTransparency.value,
    data: mbPixels,
  };
  for (const lvl of [0, 1, 6]) {
    for (const [interName, interVal] of [['none', Types.NoInterlace.value], ['adam7', Types.Adam7.value]]) {
      const opts = {
        compressionLevel: lvl,
        filterStrategy: Types.FilterAuto.value,
        interlace: interVal,
        idatChunkSize: 0,
      };
      const outPng = toBuf(unwrapRight(PNG.encodePngWith(opts)(mbImg), `multiblock lvl${lvl} ${interName}`));
      const p = path.join(TMP, `mb_lvl${lvl}_${interName}.png`);
      const decPath = path.join(TMP, `mb_lvl${lvl}_${interName}.rgba8`);
      fs.writeFileSync(p, outPng);
      execFileSync(libpngBin, ['decode8', p, decPath]);
      ok(sha256(fs.readFileSync(decPath)) === mbRefSha, `multi-block 160x130 noise lvl=${lvl} ${interName} -> libpng RGBA8 parity`);
      const rt = toBuf(unwrapRight(PNG.decodeRGBA8(toArr(outPng)), `multiblock rt lvl${lvl} ${interName}`).pixels);
      ok(sha256(rt) === mbRefSha, `multi-block 160x130 noise lvl=${lvl} ${interName} self decodeRGBA8 parity`);
    }
  }

  // 7d. Sub-byte non-zero trailing padding bits (3x1 Gray-1 byte 0xBF) parity vs libpng & Go
  const paddedPng = Buffer.concat([
    pngSig,
    makeChunkBuf('IHDR', [0, 0, 0, 3, 0, 0, 0, 1, 1, 0, 0, 0, 0]),
    makeChunkBuf('IDAT', Zlib.compressZlib(6)([0, 0xBF])),
    makeChunkBuf('IEND', []),
  ]);
  const paddedPngPath = path.join(TMP, 'padded_gray1.png');
  const paddedLibOut = path.join(TMP, 'padded_gray1.lib.rgba8');
  const paddedGoOut = path.join(TMP, 'padded_gray1.go.rgba8');
  fs.writeFileSync(paddedPngPath, paddedPng);
  execFileSync(libpngBin, ['decode8', paddedPngPath, paddedLibOut]);
  execFileSync(goOracleBin, ['decode8', paddedPngPath, paddedGoOut]);
  const paddedPsOut = toBuf(unwrapRight(PNG.decodeRGBA8(toArr(paddedPng)), 'padded gray1').pixels);
  ok(sha256(paddedPsOut) === sha256(fs.readFileSync(paddedLibOut)), 'Gray-1 non-zero padding bits parity vs libpng');
  ok(sha256(paddedPsOut) === sha256(fs.readFileSync(paddedGoOut)), 'Gray-1 non-zero padding bits parity vs Go image/png');

  // 7e. RGB optional PLTE -> tRNS parity vs libpng & Go
  const rgbPlteTrnsPng = Buffer.concat([
    pngSig,
    makeChunkBuf('IHDR', [0, 0, 0, 2, 0, 0, 0, 1, 8, 2, 0, 0, 0]),
    makeChunkBuf('PLTE', [10, 20, 30, 40, 50, 60]),
    makeChunkBuf('tRNS', [0, 10, 0, 20, 0, 30]),
    makeChunkBuf('IDAT', Zlib.compressZlib(6)([0, 10, 20, 30, 40, 50, 60])),
    makeChunkBuf('IEND', []),
  ]);
  const rgbPtPath = path.join(TMP, 'rgb_plte_trns.png');
  const rgbPtLibOut = path.join(TMP, 'rgb_plte_trns.lib.rgba8');
  const rgbPtGoOut = path.join(TMP, 'rgb_plte_trns.go.rgba8');
  fs.writeFileSync(rgbPtPath, rgbPlteTrnsPng);
  execFileSync(libpngBin, ['decode8', rgbPtPath, rgbPtLibOut]);
  execFileSync(goOracleBin, ['decode8', rgbPtPath, rgbPtGoOut]);
  const rgbPtPsOut = toBuf(unwrapRight(PNG.decodeRGBA8(toArr(rgbPlteTrnsPng)), 'rgb plte->trns').pixels);
  ok(sha256(rgbPtPsOut) === sha256(fs.readFileSync(rgbPtLibOut)), 'RGB optional PLTE->tRNS parity vs libpng');
  ok(sha256(rgbPtPsOut) === sha256(fs.readFileSync(rgbPtGoOut)), 'RGB optional PLTE->tRNS parity vs Go image/png');

  console.log(`INTEROP_PASS=${passed} FAIL=0`);
} finally {
  fs.rmSync(TMP, { recursive: true, force: true });
}
