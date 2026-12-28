// Differential conformance + randomized fuzzing oracle comparing purs-json
// against Node.js JSON.parse/JSON.stringify, Python 3 json, and Rust serde_json.
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";

import * as JsonBytes from "../output/Json.BytesParser/index.js";
import * as JsonParser from "../output/Json.Parser/index.js";
import * as JsonSer from "../output/Json.Serializer/index.js";
import * as JsonTape from "../output/Json.Tape/index.js";
import * as JsonTypes from "../output/Json.Types/index.js";

const isRight = (e) => e && e.constructor && e.constructor.name === "Right";
const fromRight = (e) => e.value0;

function parseBytesRaw(buf) {
  const arr = Array.from(buf);
  return JsonBytes.parseBytes(arr);
}

function parseStrRaw(str) {
  return JsonParser.parse(str);
}

function parseDirectRaw(str) {
  return JsonParser.parseStringDirect(str);
}

function stringifyCanon(v) {
  return JsonSer.stringify(v);
}

function stringifyJsCompat(v) {
  return JsonSer.stringifyWith(JsonTypes.jsCompatFormatOptions)(v);
}

// ============================================================================
// 1. JSONTestSuite differential comparison vs Node.js & Rust serde_json
// ============================================================================
const suiteDir = path.resolve("fixtures/JSONTestSuite/test_parsing");
const suiteFiles = fs.readdirSync(suiteDir).filter((f) => f.endsWith(".json")).sort();

let suiteChecked = 0;
let yMatchedNode = 0;
for (const name of suiteFiles) {
  const raw = fs.readFileSync(path.join(suiteDir, name));
  const res = parseBytesRaw(raw);
  const tapeRes = JsonTape.indexBytes(Array.from(raw));
  assert.equal(isRight(res), isRight(tapeRes), `Tape accept/reject mismatch on ${name}`);

  if (name.startsWith("y_")) {
    assert.ok(isRight(res), `Expected accept on ${name}`);
    const stage1 = JsonTape.scanStructuralIndex(Array.from(raw));
    assert.ok(isRight(stage1), `Expected scanStructuralIndex accept on ${name}`);
    const val = fromRight(res);
    const jsVal = JSON.parse(raw.toString("utf8"));
    const ourCanon = stringifyCanon(val);
    const reparsed = JSON.parse(ourCanon);
    assert.deepStrictEqual(reparsed, jsVal, `Deep value mismatch vs Node JSON.parse on ${name}`);
    // Verify -0.0 sign preservation on negative zero tests
    if (name === "y_number_minus_zero.json" || name === "y_number_negative_zero.json") {
      assert.equal(ourCanon, "[-0.0]", `Expected -0.0 preserved on ${name}`);
      assert.equal(stringifyJsCompat(val), "[0]", `Expected jsCompat to match JSON.stringify on ${name}`);
    }
    yMatchedNode++;
  } else if (name.startsWith("n_")) {
    assert.ok(!isRight(res), `Expected reject on ${name}`);
  }
  suiteChecked++;
}
console.log(`DIFF_SUITE checked=${suiteChecked} y_matched_node=${yMatchedNode}/95`);

// ============================================================================
// 2. Real-world corpora differential check vs Node.js, Python json, serde_json
// ============================================================================
const corpora = [
  "fixtures/corpora/twitter.json",
  "fixtures/corpora/citm_catalog.json",
  "fixtures/corpora/canada.json",
];

const serdeBin = fs.existsSync("build/serde_ref_target/release/serde_ref")
  ? "build/serde_ref_target/release/serde_ref"
  : fs.existsSync("build/serde_ref_target/debug/serde_ref")
    ? "build/serde_ref_target/debug/serde_ref"
    : null;

for (const file of corpora) {
  if (!fs.existsSync(file)) continue;
  const raw = fs.readFileSync(file);
  const str = raw.toString("utf8");
  const rBytes = parseBytesRaw(raw);
  const rStr = parseStrRaw(str);
  const rDirect = parseDirectRaw(str);
  const rStage1 = JsonTape.scanStructuralIndex(Array.from(raw));
  const rTape = JsonTape.indexBytes(Array.from(raw));

  assert.ok(isRight(rBytes), `parseBytes failed on ${file}`);
  assert.ok(isRight(rStr), `parse(String) failed on ${file}`);
  assert.ok(isRight(rDirect), `parseStringDirect failed on ${file}`);
  assert.ok(isRight(rStage1), `scanStructuralIndex failed on ${file}`);
  assert.ok(isRight(rTape), `indexBytes failed on ${file}`);

  const vBytes = fromRight(rBytes);
  const vStr = fromRight(rStr);
  const vDirect = fromRight(rDirect);
  const vTapeDom = fromRight(JsonTape.tapeToJson(fromRight(rTape)));

  assert.ok(JsonTypes.exactEq(vBytes)(vStr), `parseBytes != parse(String) on ${file}`);
  assert.ok(JsonTypes.exactEq(vBytes)(vDirect), `parseBytes != parseStringDirect on ${file}`);
  assert.ok(JsonTypes.exactEq(vBytes)(vTapeDom), `parseBytes != tapeToJson on ${file}`);

  // Compare semantically with Node.js JSON.parse
  const nodeVal = JSON.parse(str);
  const ourCanon = stringifyCanon(vBytes);
  const ourJs = stringifyJsCompat(vBytes);
  assert.deepStrictEqual(JSON.parse(ourJs), nodeVal, `Node deepStrictEqual mismatch on ${file}`);

  // Compare exact 64-bit integer & float preservation with Python json
  const pyCheck = execFileSync(
    "python3",
    [
      "-c",
      `import json, sys
a = json.loads(open(sys.argv[1], "rb").read().decode("utf-8"))
b = json.loads(sys.stdin.read())
assert a == b, f"Python mismatch on {sys.argv[1]}"
print("PY_OK")`,
      file,
    ],
    { input: ourCanon, encoding: "utf8", maxBuffer: 64 * 1024 * 1024 }
  ).trim();
  assert.equal(pyCheck, "PY_OK", `Python json mismatch on ${file}`);

  // Compare exact 64-bit integer & float preservation with Rust serde_json (if built)
  if (serdeBin) {
    const serdeCanon = execFileSync(serdeBin, ["parse", file], {
      encoding: "utf8",
      maxBuffer: 64 * 1024 * 1024,
    }).trim();
    // Note: serde_json sorts Map keys alphabetically (BTreeMap), so compare via Python json equality
    // (which preserves arbitrary-precision 64-bit integers AND compares objects order-independently)
    const serdePyCheck = execFileSync(
      "python3",
      [
        "-c",
        `import json, sys
parts = sys.stdin.read().split("\\n---SEP---\\n")
a = json.loads(parts[0])
b = json.loads(parts[1])
assert a == b, "serde_json value mismatch"
print("SERDE_OK")`,
      ],
      {
        input: `${ourCanon}\n---SEP---\n${serdeCanon}`,
        encoding: "utf8",
        maxBuffer: 64 * 1024 * 1024,
      }
    ).trim();
    assert.equal(serdePyCheck, "SERDE_OK", `serde_json mismatch on ${file}`);
  }

  console.log(`DIFF_CORPUS OK file=${file} bytes=${raw.length} serde=${serdeBin ? "verified" : "skipped"}`);
}

// ============================================================================
// 3. Deterministic seeded differential fuzzer (500 valid + 150 invalid cases)
//    Verified against Node.js JSON.parse/JSON.stringify, Python json, serde_json
// ============================================================================
let seed = 0x51a7f00d;
function rand() {
  seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
  return seed;
}
function randInt(n) {
  return rand() % n;
}

const trickyStrings = [
  "",
  "ascii_key",
  "hello \"world\" \\ /",
  "ctrl:\x00\x01\x02\x08\x0c\n\r\t\x1f",
  "del:\x7f",
  "latin: café naïve résumé",
  "cjk: 日本語テスト中文한국어",
  "arabic: مرحبا بالعالم",
  "emoji: 😀🚀𝄞𐐷👨‍👩‍👧‍👦",
  "mixed \\u0000 and 😀 and \n\t\"\\",
];

const trickyNumbers = [
  "0",
  "-0",
  "-0.0",
  "0.0",
  "1",
  "-1",
  "42",
  "-2147483647",
  "2147483647",
  "-2147483648",
  "2147483648",
  "9007199254740991",
  "9007199254740992",
  "9007199254740993",
  "505874924095815681",
  "9223372036854775807",
  "-9223372036854775808",
  "0.1",
  "0.2",
  "0.30000000000000004",
  "-114.071883",
  "49.000000000000114",
  "1e-6",
  "1e-7",
  "1e20",
  "1e21",
  "1e22",
  "1e-22",
  "5e-324",
  "3e-324",
  "2e-324",
  "1e-324",
  "1e-400",
  "-1e-400",
  "1.7976931348623157e308",
  "-1.7976931348623157e308",
  "0e9999999",
];

function genValidJson(depth) {
  const kind = depth >= 4 ? randInt(4) : randInt(6);
  switch (kind) {
    case 0:
      return "null";
    case 1:
      return randInt(2) === 0 ? "true" : "false";
    case 2:
      if (randInt(3) === 0) return trickyNumbers[randInt(trickyNumbers.length)];
      if (randInt(2) === 0) return String((rand() | 0));
      return ((rand() / 4294967296 - 0.5) * 1e6).toString();
    case 3: {
      const s = trickyStrings[randInt(trickyStrings.length)];
      // Sometimes emit \uXXXX surrogate escapes manually
      if (randInt(4) === 0) return '"\\uD834\\uDD1E\\u0000\\u0041"';
      return JSON.stringify(s);
    }
    case 4: {
      const len = randInt(5);
      const items = [];
      for (let i = 0; i < len; i++) items.push(genValidJson(depth + 1));
      return "[" + items.join(randInt(2) === 0 ? "," : " , ") + "]";
    }
    case 5: {
      const len = randInt(5);
      const pairs = [];
      for (let i = 0; i < len; i++) {
        const k = JSON.stringify("k" + randInt(6) + (randInt(4) === 0 ? "😀" : ""));
        pairs.push(k + (randInt(2) === 0 ? ":" : " : ") + genValidJson(depth + 1));
      }
      return "{" + pairs.join(",") + "}";
    }
  }
}

const validCases = [];
for (let i = 0; i < 500; i++) validCases.push(genValidJson(0));

// Batch check valid cases against Python & serde_json
const ourValidOutputs = [];
for (let i = 0; i < validCases.length; i++) {
  const input = validCases[i];
  const raw = Buffer.from(input, "utf8");
  const rBytes = parseBytesRaw(raw);
  const rStr = parseStrRaw(input);
  const rDirect = parseDirectRaw(input);
  const rTape = JsonTape.indexBytes(Array.from(raw));

  assert.ok(isRight(rBytes), `Fuzz valid #${i} parseBytes failed: ${input}`);
  assert.ok(isRight(rStr), `Fuzz valid #${i} parse(String) failed: ${input}`);
  assert.ok(isRight(rDirect), `Fuzz valid #${i} parseStringDirect failed: ${input}`);
  assert.ok(isRight(rTape), `Fuzz valid #${i} indexBytes failed: ${input}`);

  const v = fromRight(rBytes);
  assert.ok(JsonTypes.exactEq(v)(fromRight(rStr)), `Fuzz #${i} bytes!=str`);
  assert.ok(JsonTypes.exactEq(v)(fromRight(rDirect)), `Fuzz #${i} bytes!=direct`);
  assert.ok(JsonTypes.exactEq(v)(fromRight(JsonTape.tapeToJson(fromRight(rTape)))), `Fuzz #${i} bytes!=tape`);

  const canon = stringifyCanon(v);
  // Node deepStrictEqual (preserves -0 via stringifyCanon)
  assert.deepStrictEqual(JSON.parse(canon), JSON.parse(input), `Fuzz #${i} Node mismatch: ${input}`);
  // Roundtrip exactEq
  const rt = parseStrRaw(canon);
  assert.ok(isRight(rt) && JsonTypes.exactEq(v)(fromRight(rt)), `Fuzz #${i} roundtrip mismatch: ${canon}`);
  ourValidOutputs.push(canon);
}

// Verify all 500 fuzz outputs against Python json in one batch
const pyFuzzPayload = validCases.map((inp, i) => `${inp}\t${ourValidOutputs[i]}`).join("\n");
const pyFuzzRes = execFileSync(
  "python3",
  [
    "-c",
    `import json, sys
count = 0
for idx, line in enumerate(sys.stdin.read().splitlines()):
    inp, out = line.split("\\t", 1)
    a = json.loads(inp)
    b = json.loads(out)
    assert a == b, f"Python fuzz mismatch at {idx}: {inp} vs {out}"
    count += 1
print(f"PY_FUZZ_OK={count}")`,
  ],
  { input: pyFuzzPayload, encoding: "utf8", maxBuffer: 32 * 1024 * 1024 }
).trim();
assert.equal(pyFuzzRes, "PY_FUZZ_OK=500");

// Verify all 500 fuzz inputs against Rust serde_json in one batch
if (serdeBin) {
  const serdeLines = execFileSync(serdeBin, ["batch-stdin"], {
    input: validCases.join("\n") + "\n",
    encoding: "utf8",
    maxBuffer: 32 * 1024 * 1024,
  })
    .trim()
    .split("\n");
  assert.equal(serdeLines.length, validCases.length);
  const cmpPayload = serdeLines
    .map((line, i) => {
      assert.ok(line.startsWith("OK:"), `serde_json rejected fuzz #${i}: ${validCases[i]}`);
      return `${line.slice(3)}\t${ourValidOutputs[i]}`;
    })
    .join("\n");
  const serdeCmpRes = execFileSync(
    "python3",
    [
      "-c",
      `import json, sys
count = 0
for idx, line in enumerate(sys.stdin.read().splitlines()):
    s, o = line.split("\\t", 1)
    assert json.loads(s) == json.loads(o), f"serde fuzz mismatch at {idx}: {s} vs {o}"
    count += 1
print(f"SERDE_FUZZ_OK={count}")`,
    ],
    { input: cmpPayload, encoding: "utf8", maxBuffer: 32 * 1024 * 1024 }
  ).trim();
  assert.equal(serdeCmpRes, "SERDE_FUZZ_OK=500");
}

// 150 adversarial invalid JSON mutations
const invalidSeeds = [
  "",
  "   \t\r\n  ",
  "\u000btrue",
  "\u000ctrue",
  "\u00a0true",
  "+1",
  "-",
  "00",
  "01",
  "-01",
  "1.",
  ".1",
  "1.e2",
  "1e",
  "1e+",
  "1E-",
  "NaN",
  "Infinity",
  "-Infinity",
  "undefined",
  "True",
  "False",
  "Null",
  "[1,]",
  "[,1]",
  "[1,,2]",
  "[1 2]",
  "{\"a\":1,}",
  "{a:1}",
  "{'a':1}",
  "{\"a\" 1}",
  "{\"a\"::1}",
  "{\"a\":1 \"b\":2}",
  "\"unterminated",
  "\"bad\\escape\"",
  "\"\\x20\"",
  "\"\\u123\"",
  "\"\\u123g\"",
  "\"\\uD800\"",
  "\"\\uDC00\"",
  "\"\\uD800\\u0041\"",
  "\"\\uD800\\uD800\"",
  "\"\\uDC00\\uD800\"",
  "\"raw\nnewline\"",
  "\"raw\ttab\"",
  "\"raw\x00nul\"",
  "true false",
  "[] {}",
  "[1][2]",
  "1e309",
  "-1e309",
];
// Add 99 randomized truncations/corruptions of valid JSON
const invalidCases = [...invalidSeeds];
for (let i = 0; i < 99; i++) {
  const base = validCases[i % validCases.length];
  if (base.length > 2) {
    const cut = 1 + randInt(base.length - 1);
    const trunc = base.slice(0, cut);
    // Only add if actually invalid according to Node JSON.parse
    try {
      JSON.parse(trunc);
    } catch {
      invalidCases.push(trunc);
    }
  }
}
let invalidRejected = 0;
for (const bad of invalidCases) {
  const raw = Buffer.from(bad, "utf8");
  assert.ok(!isRight(parseBytesRaw(raw)), `parseBytes should reject invalid: ${JSON.stringify(bad)}`);
  assert.ok(!isRight(parseStrRaw(bad)), `parse(String) should reject invalid: ${JSON.stringify(bad)}`);
  assert.ok(!isRight(parseDirectRaw(bad)), `parseStringDirect should reject invalid: ${JSON.stringify(bad)}`);
  assert.ok(!isRight(JsonTape.indexBytes(Array.from(raw))), `indexBytes should reject invalid: ${JSON.stringify(bad)}`);
  invalidRejected++;
}

console.log(
  `DIFF_FUZZ valid=500/500 (Node+Python+${serdeBin ? "serde_json" : "no-serde"}) invalid_rejected=${invalidRejected}/${invalidCases.length}`
);

// ============================================================================
// 4. JS-specific lone UTF-16 surrogate serialization sanitization check
//    (programmatically constructed JString with lone surrogates must serialize
//    to valid UTF-8 RFC 8259 JSON accepted by all parsers + Python + serde_json)
// ============================================================================
const loneSurrogateInputs = [
  ["lone high", "\uD800", "\uFFFD"],
  ["lone low", "\uDC00", "\uFFFD"],
  ["wrapped high", "a\uD800b", "a\uFFFDb"],
  ["two highs", "\uD800\uD800", "\uFFFD\uFFFD"],
  ["reversed pair", "\uDC00\uD800", "\uFFFD\uFFFD"],
  ["valid emoji + lone", "😀\uD800x", "😀\uFFFDx"],
];
for (const [label, badStr, expectedSanitized] of loneSurrogateInputs) {
  const jv = JsonTypes.JString.create(badStr);
  const serialized = stringifyCanon(jv);
  const expectedJson = JSON.stringify(expectedSanitized);
  assert.equal(serialized, expectedJson, `lone surrogate sanitize mismatch (${label})`);
  const pStr = parseStrRaw(serialized);
  const pDirect = parseDirectRaw(serialized);
  const pBytes = parseBytesRaw(Buffer.from(serialized, "utf8"));
  const pTape = JsonTape.indexBytes(Array.from(Buffer.from(serialized, "utf8")));
  assert.ok(isRight(pStr), `parse rejected sanitized (${label}): ${serialized}`);
  assert.ok(isRight(pDirect), `parseStringDirect rejected sanitized (${label}): ${serialized}`);
  assert.ok(isRight(pBytes), `parseBytes rejected sanitized (${label}): ${serialized}`);
  assert.ok(isRight(pTape), `indexBytes rejected sanitized (${label}): ${serialized}`);
  assert.equal(JSON.parse(serialized), expectedSanitized, `Node JSON.parse mismatch (${label})`);
  if (serdeBin) {
    const serdeOut = execFileSync(serdeBin, ["parse-stdin"], {
      input: serialized,
      encoding: "utf8",
    }).trim();
    assert.equal(serdeOut, expectedJson, `serde_json rejected sanitized (${label})`);
  }
}
console.log(`DIFF_SURROGATES sanitized=${loneSurrogateInputs.length}/${loneSurrogateInputs.length}`);
