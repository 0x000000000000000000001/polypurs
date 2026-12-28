#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SPAGO_P="${SPAGO_P:-/Users/0x1/Documents/htdocs/polypurs/run/bak/js/spago/p}"
OUT_DIR="${TMPDIR:-/tmp}/purs-jq-test-purs"

mkdir -p "$OUT_DIR"

PURS_SRCS=("$ROOT/src/**/*.purs" "$ROOT/test/**/*.purs")
for p in "$SPAGO_P"/*; do
  PURS_SRCS+=("$p/src/**/*.purs")
done

echo "[test.sh] Compiling purs-jq + conformance suite with official purs..."
purs compile "${PURS_SRCS[@]}" -o "$OUT_DIR"

echo "[test.sh] Running PureScript conformance suite..."
TEST_OUT="$(node --input-type=module -e "import('$OUT_DIR/Test.Main/index.js').then(m => m.main())")"
printf '%s\n' "$TEST_OUT"

if ! printf '%s\n' "$TEST_OUT" | grep -q '^PURS_JQ_TEST_STATUS=PASS$'; then
  echo "[test.sh] FAILED: PureScript conformance suite reported failures." >&2
  exit 1
fi

if command -v jq >/dev/null 2>&1; then
  echo "[test.sh] Running live differential parity check against $(command -v jq) ($(jq --version))..."
  node --input-type=module -e "
import { spawnSync } from 'node:child_process';
import { allCases, allFuzzCases } from '$OUT_DIR/Test.Main/index.js';
import { run } from '$OUT_DIR/Jq/index.js';

let matched = 0, skipped = 0, diffs = 0;
for (const tc of allCases) {
  if (tc.jq17Skip) { skipped++; continue; }
  const p = spawnSync('jq', ['-c', '--', tc.query], { input: tc.input, encoding: 'utf8', timeout: 5000 });
  if (p.error) {
    console.error('DIFF [' + tc.name + '] jq spawn error: ' + p.error.message);
    diffs++;
    continue;
  }
  const jqOk = p.status === 0;
  const jqOuts = jqOk ? (p.stdout.trim() === '' ? [] : p.stdout.trimEnd().split('\n')) : null;
  const psRes = run(tc.query)(tc.input);
  const psOk = psRes.constructor.name === 'Right';
  const psOuts = psOk ? psRes.value0 : null;
  if (jqOk !== psOk) {
    console.error('DIFF [' + tc.name + '] jqOk=' + jqOk + ' psOk=' + psOk);
    diffs++;
  } else if (jqOk) {
    if (jqOuts.length !== psOuts.length || jqOuts.some((s, i) => s !== psOuts[i])) {
      console.error('DIFF [' + tc.name + '] jq=' + JSON.stringify(jqOuts) + ' ps=' + JSON.stringify(psOuts));
      diffs++;
    } else {
      matched++;
    }
  } else {
    matched++;
  }
}
console.log('LIVE_JQ_DIFF matched=' + matched + ' skipped=' + skipped + ' diffs=' + diffs + ' total=' + allCases.length);

let fMatched = 0, fDiffs = 0;
for (const fc of allFuzzCases) {
  const p = spawnSync('jq', ['-c', '--', fc.query], { input: fc.input, encoding: 'utf8', timeout: 5000 });
  if (p.error) {
    console.error('FUZZ_DIFF [' + fc.name + '] jq spawn error: ' + p.error.message);
    fDiffs++;
    continue;
  }
  const jqOk = p.status === 0;
  const jqOuts = jqOk ? (p.stdout.trim() === '' ? [] : p.stdout.trimEnd().split('\n')) : null;
  const psRes = run(fc.query)(fc.input);
  const psOk = psRes.constructor.name === 'Right';
  const psOuts = psOk ? psRes.value0 : null;
  if (jqOk !== psOk) {
    console.error('FUZZ_DIFF [' + fc.name + '] query=' + fc.query + ' input=' + fc.input + ' jqOk=' + jqOk + ' psOk=' + psOk + ' jqErr=' + (p.stderr || '').trim().split('\n')[0] + ' psVal=' + JSON.stringify(psRes.value0));
    fDiffs++;
  } else if (jqOk) {
    if (jqOuts.length !== psOuts.length || jqOuts.some((s, i) => s !== psOuts[i])) {
      console.error('FUZZ_DIFF [' + fc.name + '] query=' + fc.query + ' input=' + fc.input + ' jq=' + JSON.stringify(jqOuts) + ' ps=' + JSON.stringify(psOuts));
      fDiffs++;
    } else {
      fMatched++;
    }
  } else {
    fMatched++;
  }
}
console.log('LIVE_JQ_FUZZ_DIFF matched=' + fMatched + ' diffs=' + fDiffs + ' total=' + allFuzzCases.length);
if (diffs > 0 || fDiffs > 0) process.exit(1);
"
else
  echo "[test.sh] Note: system jq not found; skipped live differential check."
fi

echo "[test.sh] ALL CHECKS PASSED."
