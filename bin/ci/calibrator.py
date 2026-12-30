#!/usr/bin/env python3
"""Universal CI benchmark calibration, normalization, thresholds, and 2-pass A/B engine.

Single source of truth shared across all polypurs-backed backend CIs
(purust, gopurs, purjs, phpurs, pypurs, javapurs, sharpurs, purwgsl).

Design:
1. Universal deterministic multi-profile runner probe (~50 ms total):
   - Profile A (`cpu_alu`): ~25 ms integer/bitmix + branchy ALU kernel (exact checksum).
   - Profile B (`mem_alloc`): ~25 ms L3/DRAM streaming + small-object alloc/free churn
     kernel (exact checksum).
   - Interleaved before and after each benchmark group (`probe_mid = (before + after) / 2`)
     to cancel GitHub Actions SKU and noisy-neighbor variance on BOTH runtime and
     compile time.
2. Hand-written reference normalization (`bench_ms / ref_ms`) supported alongside
   universal probe normalization (`bench_ms / probe_mid_ms`).
3. Unified 2-layer / 2-pass thresholds:
   - Layer 1 (deterministic, 0% noise): exact oracles; blocking at +2%..+5% on heap
     allocations and emitted code/binary size (with byte noise floor).
   - Layer 2 Pass 1 (systematic, fast, normalized ratios):
       * Warning at +5% (runtime and compile time).
       * Blocking at +10% (normalized runtime) and +15% (normalized compile time;
         configurable +10%..+15%).
   - Layer 2 Pass 2 (conditional paired interleaved ABBA escalation):
       * Triggered ONLY when Pass 1 crosses the alert threshold (+5% / +10%) AND a
         baseline compiler (`--base-compiler`) is available.
       * Runs interleaved pairs (A, B, B, A, ...) on the exact same runner at the exact
         same instant (~1-2% residual noise) and enforces a strict +5% blocking gate
         (zero CI overhead when Pass 1 is green).
"""

import argparse
import json
import math
import os
from pathlib import Path
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True

DEFAULT_THRESHOLDS = {
    # Layer 1: deterministic (0% CPU noise)
    "alloc_warn_ratio": 1.02,
    "alloc_fail_ratio": 1.05,
    "alloc_min_delta_bytes": 256,
    "code_size_warn_ratio": 1.02,
    "code_size_fail_ratio": 1.05,
    "code_size_min_delta_bytes": 1024,
    # Layer 2 Pass 1: systematic normalized ratios
    "runtime_warn_ratio": 1.05,
    "runtime_fail_ratio": 1.10,
    "runtime_min_delta_ms": 0.25,
    "compile_warn_ratio": 1.05,
    "compile_fail_ratio": 1.15,
    "compile_min_delta_ms": 150.0,
    # Layer 2 Pass 2: conditional paired interleaved ABBA escalation
    "ab_escalation_trigger_ratio": 1.05,
    "ab_fail_ratio": 1.05,
    "ab_runtime_min_delta_ms": 0.25,
    "ab_compile_min_delta_ms": 150.0,
    "ab_pairs": 7,
    "ab_warmup_pairs": 1,
    # Probe stability check
    "probe_max_drift_ratio": 0.25,
}

# Deterministic C11 -O3 multi-profile probe (~25ms CPU/ALU + ~25ms memory/alloc on typical CI CPUs).
_PROBE_C_SRC = r"""
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

static double now_ms(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec * 1000.0 + (double)ts.tv_nsec / 1e6;
}

static uint64_t cpu_alu_kernel(uint64_t iters) {
    uint64_t a = 0x9e3779b97f4a7c15ULL;
    uint64_t b = 0xbf58476d1ce4e5b9ULL;
    uint64_t c = 0x94d049bb133111ebULL;
    for (uint64_t i = 0; i < iters; i++) {
        uint64_t x = a ^ (i * 0x2545f4914f6cdd1dULL);
        x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9ULL;
        if ((x & 3ULL) == 0ULL) {
            a = (a << 7) | (a >> 57);
            a ^= x + b;
        } else if ((x & 3ULL) == 1ULL) {
            b = (b + x) ^ (c >> 11);
        } else {
            c = (c * 31ULL) + (x ^ a);
        }
    }
    return a ^ b ^ c;
}

static uint64_t mem_alloc_kernel(size_t buf_words, size_t alloc_rounds) {
    uint64_t *src = (uint64_t *)malloc(buf_words * sizeof(uint64_t));
    uint64_t *dst = (uint64_t *)malloc(buf_words * sizeof(uint64_t));
    if (!src || !dst) {
        free(src);
        free(dst);
        return 0;
    }
    uint64_t acc = 0x123456789abcdef0ULL;
    for (size_t i = 0; i < buf_words; i++) {
        src[i] = (uint64_t)i * 0x9e3779b97f4a7c15ULL ^ acc;
    }
    for (size_t pass = 0; pass < 4; pass++) {
        memcpy(dst, src, buf_words * sizeof(uint64_t));
        for (size_t i = 0; i < buf_words; i += 8) {
            uint64_t v = dst[i];
            acc ^= v + (uint64_t)pass;
            src[i] = v ^ acc;
        }
    }
    free(src);
    free(dst);

    void *slots[64];
    memset(slots, 0, sizeof(slots));
    for (size_t r = 0; r < alloc_rounds; r++) {
        size_t idx = r & 63U;
        if (slots[idx]) {
            uint64_t *oldp = (uint64_t *)slots[idx];
            acc ^= oldp[0] + oldp[1];
            free(slots[idx]);
        }
        size_t sz = 32U + ((r * 29U) & 255U);
        uint64_t *p = (uint64_t *)malloc(sz);
        if (!p) {
            break;
        }
        p[0] = acc ^ (uint64_t)r;
        p[1] = (uint64_t)sz * 0x517cc1b727220a95ULL;
        slots[idx] = p;
    }
    for (size_t i = 0; i < 64; i++) {
        if (slots[i]) {
            uint64_t *oldp = (uint64_t *)slots[i];
            acc ^= oldp[0] + oldp[1];
            free(slots[i]);
        }
    }
    return acc;
}

int main(int argc, char **argv) {
    uint64_t cpu_iters = (argc > 1) ? strtoull(argv[1], NULL, 10) : 12000000ULL;
    size_t buf_words = (argc > 2) ? (size_t)strtoull(argv[2], NULL, 10) : 524288U; /* 4 MiB each */
    size_t alloc_rounds = (argc > 3) ? (size_t)strtoull(argv[3], NULL, 10) : 80000U;

    /* Short warmup */
    volatile uint64_t w = cpu_alu_kernel(cpu_iters / 16ULL);
    (void)w;

    double t0 = now_ms();
    uint64_t c_chk = cpu_alu_kernel(cpu_iters);
    double t1 = now_ms();
    uint64_t m_chk = mem_alloc_kernel(buf_words, alloc_rounds);
    double t2 = now_ms();

    double cpu_ms = t1 - t0;
    double mem_ms = t2 - t1;
    printf("{\"kind\":\"c11\",\"cpu_ms\":%.4f,\"mem_ms\":%.4f,\"total_ms\":%.4f,\"cpu_checksum\":\"%016llx\",\"mem_checksum\":\"%016llx\"}\n",
           cpu_ms, mem_ms, cpu_ms + mem_ms,
           (unsigned long long)c_chk, (unsigned long long)m_chk);
    return 0;
}
"""

EXPECTED_C_CPU_CHECKSUM = None
EXPECTED_C_MEM_CHECKSUM = None


class UniversalCalibrator:
    """Compiles (once) and runs the ~50 ms multi-profile runner calibration probe."""

    def __init__(self, cache_dir=None, cpu_iters=9_500_000, buf_words=4_194_304, alloc_rounds=320_000):
        self.cpu_iters = cpu_iters
        self.buf_words = buf_words
        self.alloc_rounds = alloc_rounds
        self._owned_tmp = None
        if cache_dir is None:
            self._owned_tmp = tempfile.mkdtemp(prefix="polypurs-cal-")
            self.cache_dir = Path(self._owned_tmp)
        else:
            self.cache_dir = Path(cache_dir)
            self.cache_dir.mkdir(parents=True, exist_ok=True)
        self.probe_bin = self._compile_c_probe()
        self._ref_checksums = None

    def close(self):
        if self._owned_tmp and os.path.isdir(self._owned_tmp):
            shutil.rmtree(self._owned_tmp, ignore_errors=True)
            self._owned_tmp = None

    def _compile_c_probe(self):
        cc = os.environ.get("CC") or shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
        if not cc:
            return None
        src = self.cache_dir / "polypurs_probe.c"
        bin_path = self.cache_dir / "polypurs_probe"
        if bin_path.is_file() and os.access(bin_path, os.X_OK):
            return bin_path
        src.write_text(_PROBE_C_SRC, encoding="utf-8")
        res = subprocess.run(
            [cc, "-O3", "-std=gnu11", str(src), "-o", str(bin_path)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if res.returncode != 0:
            return None
        return bin_path

    def _probe_python_fallback(self):
        # Deterministic fallback (~45ms total) if no C compiler exists.
        t0 = time.perf_counter()
        a = 0x9E3779B9
        b = 0xBF58476D
        for i in range(250_000):
            x = (a ^ ((i * 31) & 0xFFFFFFFF)) & 0xFFFFFFFF
            if (x & 3) == 0:
                a = ((a << 5) | (a >> 27)) & 0xFFFFFFFF
                a ^= (x + b) & 0xFFFFFFFF
            else:
                b = ((b + x) ^ (a >> 7)) & 0xFFFFFFFF
        t1 = time.perf_counter()
        buf = bytearray(2 * 1024 * 1024)
        for p in range(4):
            buf[0::64] = bytes([(p + i) & 255 for i in range(len(buf) // 64)])
        slots = [None] * 64
        acc = a ^ b
        for r in range(20_000):
            idx = r & 63
            if slots[idx] is not None:
                acc ^= slots[idx][0]
            slots[idx] = (acc ^ r, r * 17)
        t2 = time.perf_counter()
        cpu_ms = (t1 - t0) * 1000.0
        mem_ms = (t2 - t1) * 1000.0
        return {
            "kind": "python",
            "cpu_ms": round(cpu_ms, 4),
            "mem_ms": round(mem_ms, 4),
            "total_ms": round(cpu_ms + mem_ms, 4),
            "composite_ms": round(math.sqrt(max(cpu_ms, 1e-6) * max(mem_ms, 1e-6)), 4),
            "cpu_checksum": f"{(a ^ b):08x}",
            "mem_checksum": f"{(acc & 0xFFFFFFFF):08x}",
        }

    def run_probe(self):
        if self.probe_bin is not None:
            res = subprocess.run(
                [
                    str(self.probe_bin),
                    str(self.cpu_iters),
                    str(self.buf_words),
                    str(self.alloc_rounds),
                ],
                capture_output=True,
                text=True,
                timeout=30,
            )
            if res.returncode != 0:
                raise RuntimeError(f"Calibration probe failed: {res.stderr or res.stdout}")
            data = json.loads(res.stdout.strip())
            cpu_ms = max(float(data["cpu_ms"]), 1e-4)
            mem_ms = max(float(data["mem_ms"]), 1e-4)
            data["composite_ms"] = round(math.sqrt(cpu_ms * mem_ms), 4)
        else:
            data = self._probe_python_fallback()

        chk = (data["cpu_checksum"], data["mem_checksum"])
        if self._ref_checksums is None:
            self._ref_checksums = chk
        elif chk != self._ref_checksums:
            raise RuntimeError(f"Non-deterministic probe checksum: {chk} != {self._ref_checksums}")
        return data

    def measure_interleaved(self, fn, profile="composite", rounds=3, warmup=1, max_drift_ratio=None):
        """Measure callable `fn()` interleaved with before/after universal probes.

        `fn()` must return a tuple `(elapsed_ms, payload)` or just `payload`
        (if `payload` is not a `(float, any)` pair, wall-clock around `fn()` is timed).
        Returns median raw ms, median normalized ratio (`raw_ms / probe_mid_ms`),
        probe drift stats, and the last payload.
        """
        max_drift = (
            DEFAULT_THRESHOLDS["probe_max_drift_ratio"]
            if max_drift_ratio is None
            else float(max_drift_ratio)
        )
        for _ in range(warmup):
            fn()

        raw_samples = []
        norm_samples = []
        probe_samples = []
        drifts = []
        last_payload = None

        for _ in range(rounds):
            p_before = self.run_probe()
            t0 = time.perf_counter()
            out = fn()
            wall_ms = (time.perf_counter() - t0) * 1000.0
            p_after = self.run_probe()

            if isinstance(out, tuple) and len(out) == 2 and isinstance(out[0], (int, float)):
                elapsed_ms, last_payload = float(out[0]), out[1]
            else:
                elapsed_ms, last_payload = wall_ms, out

            key = {"cpu": "cpu_ms", "mem": "mem_ms", "total": "total_ms"}.get(profile, "composite_ms")
            pb = float(p_before[key])
            pa = float(p_after[key])
            p_mid = 0.5 * (pb + pa)
            drift = abs(pa - pb) / max(p_mid, 1e-6)
            raw_samples.append(elapsed_ms)
            probe_samples.append(p_mid)
            norm_samples.append(elapsed_ms / max(p_mid, 1e-6))
            drifts.append(drift)

        return {
            "profile": profile,
            "rounds": rounds,
            "raw_median_ms": round(statistics.median(raw_samples), 4),
            "raw_samples_ms": [round(x, 4) for x in raw_samples],
            "probe_median_ms": round(statistics.median(probe_samples), 4),
            "norm_median_ratio": round(statistics.median(norm_samples), 6),
            "norm_samples_ratio": [round(x, 6) for x in norm_samples],
            "max_probe_drift": round(max(drifts) if drifts else 0.0, 4),
            "probe_stable": (max(drifts) <= max_drift) if drifts else True,
            "payload": last_payload,
        }


def run_paired_ab(base_fn, head_fn, pairs=7, warmup_pairs=1):
    """Run paired interleaved ABBA measurements (`base_fn` vs `head_fn`) on the same runner.

    Alternates order every pair (A-B, B-A, A-B, B-A, ...) to cancel monotonic thermal
    or load drift. Each callable returns `elapsed_ms` (float) or `(elapsed_ms, payload)`.
    Returns median paired ratio `median(head_i / base_i)` and raw sample lists.
    """
    def _time(fn):
        t0 = time.perf_counter()
        out = fn()
        wall = (time.perf_counter() - t0) * 1000.0
        if isinstance(out, tuple) and len(out) == 2 and isinstance(out[0], (int, float)):
            return float(out[0]), out[1]
        if isinstance(out, (int, float)):
            return float(out), None
        return wall, out

    for _ in range(warmup_pairs):
        _time(base_fn)
        _time(head_fn)

    base_samples = []
    head_samples = []
    pair_ratios = []
    last_base_payload = None
    last_head_payload = None

    for idx in range(pairs):
        if idx % 2 == 0:
            b_ms, last_base_payload = _time(base_fn)
            h_ms, last_head_payload = _time(head_fn)
        else:
            h_ms, last_head_payload = _time(head_fn)
            b_ms, last_base_payload = _time(base_fn)
        base_samples.append(b_ms)
        head_samples.append(h_ms)
        pair_ratios.append(h_ms / max(b_ms, 1e-6))

    base_med = statistics.median(base_samples)
    head_med = statistics.median(head_samples)
    ratio_med = statistics.median(pair_ratios)
    return {
        "pairs": pairs,
        "base_median_ms": round(base_med, 4),
        "head_median_ms": round(head_med, 4),
        "delta_ms": round(head_med - base_med, 4),
        "paired_median_ratio": round(ratio_med, 6),
        "base_samples_ms": [round(x, 4) for x in base_samples],
        "head_samples_ms": [round(x, 4) for x in head_samples],
        "pair_ratios": [round(x, 6) for x in pair_ratios],
        "base_payload": last_base_payload,
        "head_payload": last_head_payload,
    }


def evaluate_metric(
    name,
    kind,
    current_value,
    baseline_value,
    raw_delta=None,
    thresholds=None,
    ab_result=None,
):
    """Evaluate a single Layer-1 or Layer-2 metric against unified thresholds.

    `kind` is one of:
      - "alloc"      (Layer 1 deterministic, bytes/op or allocs/op)
      - "code_size"  (Layer 1 deterministic, emitted/binary bytes)
      - "runtime"    (Layer 2 normalized ratio, Pass 1 + optional Pass 2 ABBA)
      - "compile"    (Layer 2 normalized ratio, Pass 1 + optional Pass 2 ABBA)

    Returns dict with `status` in {"pass", "warn", "fail", "escalate_ab"}.
    """
    t = dict(DEFAULT_THRESHOLDS)
    if thresholds:
        t.update(thresholds)

    if baseline_value is None or baseline_value <= 0:
        return {
            "name": name,
            "kind": kind,
            "status": "pass",
            "ratio": 1.0,
            "reason": "no baseline recorded yet",
        }

    ratio = float(current_value) / float(baseline_value)
    delta = (float(current_value) - float(baseline_value)) if raw_delta is None else float(raw_delta)

    if kind == "alloc":
        min_d = float(t["alloc_min_delta_bytes"])
        if ratio > t["alloc_fail_ratio"] and delta > min_d:
            return {"name": name, "kind": kind, "status": "fail", "ratio": round(ratio, 4), "delta": delta,
                    "reason": f"Layer 1 alloc regression +{(ratio - 1.0)*100:.1f}% (>{(t['alloc_fail_ratio']-1)*100:.0f}%, +{delta:.0f}B)"}
        if ratio > t["alloc_warn_ratio"] and delta > min_d:
            return {"name": name, "kind": kind, "status": "warn", "ratio": round(ratio, 4), "delta": delta,
                    "reason": f"Layer 1 alloc increase +{(ratio - 1.0)*100:.1f}% (+{delta:.0f}B)"}
        return {"name": name, "kind": kind, "status": "pass", "ratio": round(ratio, 4), "delta": delta, "reason": "ok"}

    if kind == "code_size":
        min_d = float(t["code_size_min_delta_bytes"])
        if ratio > t["code_size_fail_ratio"] and delta > min_d:
            return {"name": name, "kind": kind, "status": "fail", "ratio": round(ratio, 4), "delta": delta,
                    "reason": f"Layer 1 code-size regression +{(ratio - 1.0)*100:.1f}% (>{(t['code_size_fail_ratio']-1)*100:.0f}%, +{delta:.0f}B)"}
        if ratio > t["code_size_warn_ratio"] and delta > min_d:
            return {"name": name, "kind": kind, "status": "warn", "ratio": round(ratio, 4), "delta": delta,
                    "reason": f"Layer 1 code-size increase +{(ratio - 1.0)*100:.1f}% (+{delta:.0f}B)"}
        return {"name": name, "kind": kind, "status": "pass", "ratio": round(ratio, 4), "delta": delta, "reason": "ok"}

    if kind in ("runtime", "compile"):
        warn_r = float(t[f"{kind}_warn_ratio"])
        fail_r = float(t[f"{kind}_fail_ratio"])
        min_d = float(t[f"{kind}_min_delta_ms"])
        ab_min_d = float(t[f"ab_{kind}_min_delta_ms"])
        ab_fail = float(t["ab_fail_ratio"])

        # Pass 2 paired ABBA takes precedence whenever it was executed.
        if ab_result is not None:
            ab_ratio = float(ab_result["paired_median_ratio"])
            ab_delta = float(ab_result["delta_ms"])
            if ab_ratio >= ab_fail and ab_delta >= ab_min_d:
                return {
                    "name": name,
                    "kind": kind,
                    "status": "fail",
                    "pass1_ratio": round(ratio, 4),
                    "ratio": round(ab_ratio, 4),
                    "delta_ms": round(ab_delta, 3),
                    "reason": f"Pass 2 paired ABBA confirmed +{(ab_ratio - 1.0)*100:.1f}% regression (>= +{(ab_fail - 1.0)*100:.0f}%, +{ab_delta:.2f} ms)",
                }
            return {
                "name": name,
                "kind": kind,
                "status": "pass",
                "pass1_ratio": round(ratio, 4),
                "ratio": round(ab_ratio, 4),
                "delta_ms": round(ab_delta, 3),
                "reason": f"Pass 2 paired ABBA cleared Pass 1 alert (paired {(ab_ratio - 1.0)*100:+.1f}%, {ab_delta:+.2f} ms)",
            }

        # Pass 1 verdict (when no ABBA result yet)
        if ratio >= fail_r and delta >= min_d:
            return {
                "name": name,
                "kind": kind,
                "status": "fail",
                "ratio": round(ratio, 4),
                "delta_ms": round(delta, 3),
                "needs_ab": True,
                "reason": f"Pass 1 normalized {kind} regression +{(ratio - 1.0)*100:.1f}% (>= +{(fail_r - 1.0)*100:.0f}%, +{delta:.2f} ms)",
            }
        if ratio >= warn_r and delta >= min_d:
            return {
                "name": name,
                "kind": kind,
                "status": "warn",
                "ratio": round(ratio, 4),
                "delta_ms": round(delta, 3),
                "needs_ab": ratio >= float(t["ab_escalation_trigger_ratio"]),
                "reason": f"Pass 1 normalized {kind} warning +{(ratio - 1.0)*100:.1f}% (>= +{(warn_r - 1.0)*100:.0f}%, +{delta:.2f} ms)",
            }
        return {
            "name": name,
            "kind": kind,
            "status": "pass",
            "ratio": round(ratio, 4),
            "delta_ms": round(delta, 3),
            "needs_ab": False,
            "reason": "ok",
        }

    raise ValueError(f"Unsupported metric kind: {kind}")


def main(argv=None):
    ap = argparse.ArgumentParser(description="Polypurs universal CI runner calibrator & threshold evaluator.")
    ap.add_argument("--probe-json", action="store_true", help="Run universal ~50ms multi-profile probe and print JSON.")
    ap.add_argument("--rounds", type=int, default=3, help="Number of probe rounds for --probe-json (default: 3).")
    ap.add_argument("--thresholds-json", action="store_true", help="Print shared unified thresholds JSON.")
    ap.add_argument("--cache-dir", help="Optional directory to cache compiled C probe binary.")
    args = ap.parse_args(argv)

    if args.thresholds_json:
        print(json.dumps(DEFAULT_THRESHOLDS, indent=2))
        return 0

    if args.probe_json:
        cal = UniversalCalibrator(cache_dir=args.cache_dir)
        try:
            samples = [cal.run_probe() for _ in range(max(1, args.rounds))]
            out = {
                "kind": samples[0]["kind"],
                "rounds": len(samples),
                "cpu_ms": round(statistics.median(s["cpu_ms"] for s in samples), 4),
                "mem_ms": round(statistics.median(s["mem_ms"] for s in samples), 4),
                "total_ms": round(statistics.median(s["total_ms"] for s in samples), 4),
                "composite_ms": round(statistics.median(s["composite_ms"] for s in samples), 4),
                "cpu_checksum": samples[0]["cpu_checksum"],
                "mem_checksum": samples[0]["mem_checksum"],
                "samples": samples,
            }
            print(json.dumps(out, indent=2))
        finally:
            cal.close()
        return 0

    ap.print_help()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
