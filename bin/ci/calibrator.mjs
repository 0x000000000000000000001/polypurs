// Zero-dependency ESM bridge to polypurs/bin/ci/calibrator.py.
// Allows Node.js CI benchmark guards across purust, purjs, phpurs, and pypurs
// to share the exact same ~50ms C11 multi-profile runner probe, unified Layer-1 /
// Layer-2 thresholds, interleaved normalization, and conditional Pass-2 ABBA
// escalation without duplicating calibration logic.

import { spawnSync } from "node:child_process";
import path from "node:path";
import { fileURLToPath } from "node:url";

const HERE = path.dirname(fileURLToPath(import.meta.url));
export const CALIBRATOR_PY = path.join(HERE, "calibrator.py");

export const DEFAULT_THRESHOLDS = Object.freeze({
  // Layer 1: deterministic (0% CPU noise)
  alloc_warn_ratio: 1.02,
  alloc_fail_ratio: 1.05,
  alloc_min_delta_bytes: 256,
  code_size_warn_ratio: 1.02,
  code_size_fail_ratio: 1.05,
  code_size_min_delta_bytes: 1024,
  // Layer 2 Pass 1: systematic normalized ratios
  runtime_warn_ratio: 1.05,
  runtime_fail_ratio: 1.1,
  runtime_min_delta_ms: 0.25,
  compile_warn_ratio: 1.05,
  compile_fail_ratio: 1.15,
  compile_min_delta_ms: 150.0,
  // Layer 2 Pass 2: conditional paired interleaved ABBA escalation
  ab_escalation_trigger_ratio: 1.05,
  ab_fail_ratio: 1.05,
  ab_runtime_min_delta_ms: 0.25,
  ab_compile_min_delta_ms: 150.0,
  ab_pairs: 7,
  ab_warmup_pairs: 1,
  // Probe stability check
  probe_max_drift_ratio: 0.25,
});

const median = (xs) => {
  const s = [...xs].sort((a, b) => a - b);
  const m = Math.floor(s.length / 2);
  return s.length % 2 === 1 ? s[m] : 0.5 * (s[m - 1] + s[m]);
};

export function runUniversalProbe({ rounds = 1, cacheDir = null } = {}) {
  const args = ["-B", CALIBRATOR_PY, "--probe-json", "--rounds", String(rounds)];
  if (cacheDir) args.push("--cache-dir", String(cacheDir));
  const res = spawnSync("python3", args, {
    encoding: "utf8",
    timeout: 60000,
    maxBuffer: 8 * 1024 * 1024,
  });
  if (res.status !== 0) {
    throw new Error(`Universal calibration probe failed: ${res.stderr || res.stdout}`);
  }
  return JSON.parse(res.stdout.trim());
}

export function measureInterleaved(fn, { profile = "composite", rounds = 3, warmup = 1, cacheDir = null } = {}) {
  for (let i = 0; i < warmup; i += 1) fn();

  const keyMap = { cpu: "cpu_ms", mem: "mem_ms", total: "total_ms", composite: "composite_ms" };
  const key = keyMap[profile] || "composite_ms";
  const rawSamples = [];
  const normSamples = [];
  const probeSamples = [];
  const drifts = [];
  let lastPayload = null;
  let probeKind = "unknown";

  for (let i = 0; i < rounds; i += 1) {
    const pBefore = runUniversalProbe({ rounds: 1, cacheDir });
    const t0 = performance.now();
    const out = fn();
    const wallMs = performance.now() - t0;
    const pAfter = runUniversalProbe({ rounds: 1, cacheDir });
    probeKind = pAfter.kind || probeKind;

    let elapsedMs = wallMs;
    if (out && typeof out === "object" && typeof out.elapsedMs === "number") {
      elapsedMs = out.elapsedMs;
      lastPayload = out.payload;
    } else {
      lastPayload = out;
    }

    const pb = Number(pBefore[key]);
    const pa = Number(pAfter[key]);
    const pMid = 0.5 * (pb + pa);
    const drift = Math.abs(pa - pb) / Math.max(pMid, 1e-6);
    rawSamples.push(elapsedMs);
    probeSamples.push(pMid);
    normSamples.push(elapsedMs / Math.max(pMid, 1e-6));
    drifts.push(drift);
  }

  const maxDrift = drifts.length > 0 ? Math.max(...drifts) : 0;
  return {
    profile,
    probeKind,
    rounds,
    rawMedianMs: Number(median(rawSamples).toFixed(4)),
    rawSamplesMs: rawSamples.map((x) => Number(x.toFixed(4))),
    probeMedianMs: Number(median(probeSamples).toFixed(4)),
    normMedianRatio: Number(median(normSamples).toFixed(6)),
    normSamplesRatio: normSamples.map((x) => Number(x.toFixed(6))),
    maxProbeDrift: Number(maxDrift.toFixed(4)),
    probeStable: maxDrift <= DEFAULT_THRESHOLDS.probe_max_drift_ratio,
    payload: lastPayload,
  };
}

export function runPairedAB(baseFn, headFn, { pairs = DEFAULT_THRESHOLDS.ab_pairs, warmupPairs = DEFAULT_THRESHOLDS.ab_warmup_pairs } = {}) {
  const timeCall = (fn) => {
    const t0 = performance.now();
    const out = fn();
    const wallMs = performance.now() - t0;
    if (out && typeof out === "object" && typeof out.elapsedMs === "number") {
      return { ms: out.elapsedMs, payload: out.payload };
    }
    if (typeof out === "number") return { ms: out, payload: null };
    return { ms: wallMs, payload: out };
  };

  for (let i = 0; i < warmupPairs; i += 1) {
    timeCall(baseFn);
    timeCall(headFn);
  }

  const baseSamples = [];
  const headSamples = [];
  const pairRatios = [];
  let basePayload = null;
  let headPayload = null;

  for (let idx = 0; idx < pairs; idx += 1) {
    let b;
    let h;
    if (idx % 2 === 0) {
      b = timeCall(baseFn);
      h = timeCall(headFn);
    } else {
      h = timeCall(headFn);
      b = timeCall(baseFn);
    }
    baseSamples.push(b.ms);
    headSamples.push(h.ms);
    pairRatios.push(h.ms / Math.max(b.ms, 1e-6));
    basePayload = b.payload;
    headPayload = h.payload;
  }

  const baseMed = median(baseSamples);
  const headMed = median(headSamples);
  return {
    pairs,
    baseMedianMs: Number(baseMed.toFixed(4)),
    headMedianMs: Number(headMed.toFixed(4)),
    deltaMs: Number((headMed - baseMed).toFixed(4)),
    pairedMedianRatio: Number(median(pairRatios).toFixed(6)),
    baseSamplesMs: baseSamples.map((x) => Number(x.toFixed(4))),
    headSamplesMs: headSamples.map((x) => Number(x.toFixed(4))),
    pairRatios: pairRatios.map((x) => Number(x.toFixed(6))),
    basePayload,
    headPayload,
  };
}

export function evaluateMetric({
  name,
  kind,
  currentValue,
  baselineValue,
  rawDelta = null,
  thresholds = null,
  abResult = null,
}) {
  const t = { ...DEFAULT_THRESHOLDS, ...(thresholds || {}) };
  if (baselineValue == null || baselineValue <= 0) {
    return { name, kind, status: "pass", ratio: 1.0, reason: "no baseline recorded yet", needsAb: false };
  }
  const ratio = Number(currentValue) / Number(baselineValue);
  const delta = rawDelta == null ? Number(currentValue) - Number(baselineValue) : Number(rawDelta);

  if (kind === "alloc" || kind === "code_size") {
    const warnR = t[`${kind}_warn_ratio`];
    const failR = t[`${kind}_fail_ratio`];
    const minD = t[`${kind}_min_delta_bytes`];
    if (ratio > failR && delta > minD) {
      return {
        name,
        kind,
        status: "fail",
        ratio: Number(ratio.toFixed(4)),
        delta,
        needsAb: false,
        reason: `Layer 1 ${kind} regression +${((ratio - 1) * 100).toFixed(1)}% (>+${((failR - 1) * 100).toFixed(0)}%, +${delta.toFixed(0)}B)`,
      };
    }
    if (ratio > warnR && delta > minD) {
      return {
        name,
        kind,
        status: "warn",
        ratio: Number(ratio.toFixed(4)),
        delta,
        needsAb: false,
        reason: `Layer 1 ${kind} increase +${((ratio - 1) * 100).toFixed(1)}% (+${delta.toFixed(0)}B)`,
      };
    }
    return { name, kind, status: "pass", ratio: Number(ratio.toFixed(4)), delta, needsAb: false, reason: "ok" };
  }

  if (kind === "runtime" || kind === "compile") {
    const warnR = t[`${kind}_warn_ratio`];
    const failR = t[`${kind}_fail_ratio`];
    const minD = t[`${kind}_min_delta_ms`];
    const abMinD = t[`ab_${kind}_min_delta_ms`];
    const abFail = t.ab_fail_ratio;

    if (abResult != null) {
      const abRatio = Number(abResult.pairedMedianRatio ?? abResult.paired_median_ratio);
      const abDelta = Number(abResult.deltaMs ?? abResult.delta_ms);
      if (abRatio >= abFail && abDelta >= abMinD) {
        return {
          name,
          kind,
          status: "fail",
          pass1Ratio: Number(ratio.toFixed(4)),
          ratio: Number(abRatio.toFixed(4)),
          deltaMs: Number(abDelta.toFixed(3)),
          needsAb: false,
          reason: `Pass 2 paired ABBA confirmed +${((abRatio - 1) * 100).toFixed(1)}% regression (>=+${((abFail - 1) * 100).toFixed(0)}%, +${abDelta.toFixed(2)} ms)`,
        };
      }
      return {
        name,
        kind,
        status: "pass",
        pass1Ratio: Number(ratio.toFixed(4)),
        ratio: Number(abRatio.toFixed(4)),
        deltaMs: Number(abDelta.toFixed(3)),
        needsAb: false,
        reason: `Pass 2 paired ABBA cleared Pass 1 alert (paired ${((abRatio - 1) * 100 >= 0 ? "+" : "")}${((abRatio - 1) * 100).toFixed(1)}%, ${abDelta >= 0 ? "+" : ""}${abDelta.toFixed(2)} ms)`,
      };
    }

    if (ratio >= failR && delta >= minD) {
      return {
        name,
        kind,
        status: "fail",
        ratio: Number(ratio.toFixed(4)),
        deltaMs: Number(delta.toFixed(3)),
        needsAb: true,
        reason: `Pass 1 normalized ${kind} regression +${((ratio - 1) * 100).toFixed(1)}% (>=+${((failR - 1) * 100).toFixed(0)}%, +${delta.toFixed(2)} ms)`,
      };
    }
    if (ratio >= warnR && delta >= minD) {
      return {
        name,
        kind,
        status: "warn",
        ratio: Number(ratio.toFixed(4)),
        deltaMs: Number(delta.toFixed(3)),
        needsAb: ratio >= t.ab_escalation_trigger_ratio,
        reason: `Pass 1 normalized ${kind} warning +${((ratio - 1) * 100).toFixed(1)}% (>=+${((warnR - 1) * 100).toFixed(0)}%, +${delta.toFixed(2)} ms)`,
      };
    }
    return {
      name,
      kind,
      status: "pass",
      ratio: Number(ratio.toFixed(4)),
      deltaMs: Number(delta.toFixed(3)),
      needsAb: false,
      reason: "ok",
    };
  }

  throw new Error(`Unsupported metric kind: ${kind}`);
}
