#!/usr/bin/env python3
"""Reusable CI benchmark guardrail for compile-time, runtime, and allocation regressions.

Designed to be noise-resistant on shared CI runners (GitHub Actions) while catching
real compiler and runtime regressions immediately:
  1. Hard correctness & cache gates (143/143 AppWip oracles in release + --dev,
     and 100% warm-cache reuse on an unchanged incremental rebuild).
  2. Deterministic allocation gates (bytes/op & allocs/op via POLYPURS_MEMSTATS=1:
     0% CPU variance) and emitted Go source code-size gates.
  3. Compile-time phase & wall-clock circuit breakers (release cold, release warm,
     and --dev cold).
  4. Same-runner C11 -O3 normalization on the 40 algorithmic macros (macro40.c),
     cancelling runner hardware/load differences.
  5. Optional same-runner interleaved A/B comparison (--base-compiler) for tight
     PR-vs-main detection across all 143 benchmarks and compile phases.
"""
import argparse
from datetime import datetime, timezone
import json
import math
import os
from pathlib import Path
import platform
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "bin/benchmark"))
sys.path.insert(0, str(ROOT / "bin/ci"))

from calibrator import UniversalCalibrator  # noqa: E402
from status_suite import (
    all_cases,
    copy_suite_sources,
    generate_suite_module,
    suite_config,
    validate_cases_output,
)

DEFAULT_THRESHOLDS = {
    # Layer 1: deterministic allocation guardrails (0% CPU noise)
    "alloc_zero_max_bytes": 64,
    "alloc_case_warn_ratio": 1.05,
    "alloc_case_fail_ratio": 1.10,
    "alloc_case_min_delta_bytes": 1024,
    "alloc_total_warn_ratio": 1.02,
    "alloc_total_fail_ratio": 1.05,
    # Layer 1: deterministic emitted code-size guardrails (0% CPU noise)
    "code_size_warn_ratio": 1.02,
    "code_size_fail_ratio": 1.05,
    "code_size_max_file_fail_ratio": 1.25,
    # Layer 2 Pass 1: compile-time circuit breakers & universal-probe normalized ratios
    "compile_release_backend_max_s": 60.0,
    "compile_release_total_max_s": 120.0,
    "compile_warm_backend_max_s": 10.0,
    "compile_dev_backend_max_s": 30.0,
    "compile_dev_total_max_s": 90.0,
    "compile_norm_warn_ratio": 1.05,
    "compile_norm_fail_ratio": 1.15,
    "compile_norm_min_delta_s": 0.5,
    # Layer 2 Pass 1: same-runner C11 -O3 ratio guardrails on 40 algorithmic macros
    "c_ratio_geomean_warn_factor": 1.05,
    "c_ratio_geomean_fail_factor": 1.10,
    "c_ratio_mean_warn_factor": 1.08,
    "c_ratio_mean_fail_factor": 1.15,
    "c_ratio_q4_fail_factor": 1.40,
    "c_ratio_q4_min_floor": 18.0,
    "c_ratio_case_warn_factor": 1.35,
    "c_ratio_case_fail_factor": 1.80,
    "c_ratio_case_min_us": 5.0,
    # Layer 2 Pass 2: same-runner paired interleaved ABBA (head vs base) guardrails
    "ab_compile_warn_ratio": 1.03,
    "ab_compile_fail_ratio": 1.05,
    "ab_compile_min_delta_s": 0.5,
    "ab_runtime_geomean_warn_ratio": 1.03,
    "ab_runtime_geomean_fail_ratio": 1.05,
    "ab_runtime_total_warn_ratio": 1.03,
    "ab_runtime_total_fail_ratio": 1.05,
    "ab_runtime_case_warn_ratio": 1.15,
    "ab_runtime_case_fail_ratio": 1.35,
    "ab_runtime_case_min_us": 5.0,
}


def parse_gopurs_phases(text):
    """Extract structured phase timings and cache counts from gopurs log lines."""
    phases = {}
    mu_m = re.search(r"\[gopurs\] mu: (\d+) compiled, (\d+) cached \((\d+) total\)", text)
    if mu_m:
        phases["mu_compiled"] = int(mu_m.group(1))
        phases["mu_cached"] = int(mu_m.group(2))
        phases["mu_total"] = int(mu_m.group(3))
    cache_m = re.search(
        r"\[gopurs\] module cache: optimized=(\d+), reused=(\d+), emitted=(\d+), restored=(\d+)",
        text,
    )
    if cache_m:
        phases["optimized"] = int(cache_m.group(1))
        phases["reused"] = int(cache_m.group(2))
        phases["emitted"] = int(cache_m.group(3))
        phases["restored"] = int(cache_m.group(4))
    for key, label in [
        ("mu_frontend_ms", "mu frontend"),
        ("prepare_delta_ms", "prepare delta"),
        ("optimize_emit_ms", "optimize + emit"),
        ("ffi_validation_ms", "FFI validation"),
        ("go_packages_ms", "Go packages"),
        ("cache_publish_ms", "cache publish"),
        ("backend_total_ms", "backend total"),
    ]:
        m = re.search(r"\[gopurs\] " + re.escape(label) + r": (\d+) ms", text)
        if m:
            phases[key] = int(m.group(1))
    return phases


def parse_memstats_stderr(stderr_text, expected_count):
    """Parse POLYPURS_MEMSTATS lines emitted by Bench.go when POLYPURS_MEMSTATS=1."""
    rows = []
    for line in stderr_text.splitlines():
        m = re.match(r"^POLYPURS_MEMSTATS (\d+) (\d+) (\d+)$", line.strip())
        if m:
            rows.append((int(m.group(1)), int(m.group(2)), int(m.group(3))))
    if len(rows) != expected_count:
        raise ValueError(f"Expected {expected_count} POLYPURS_MEMSTATS entries, found {len(rows)}")
    result = []
    for expected_idx, (idx, b_op, a_op) in enumerate(rows):
        if idx != expected_idx:
            raise ValueError(f"Out-of-order POLYPURS_MEMSTATS index {idx}, expected {expected_idx}")
        result.append({"bytes_per_op": b_op, "allocs_per_op": a_op})
    return result


def measure_emitted_go_size(output_dir):
    """Measure generated Go source bytes (excluding vendored gopurs_runtime)."""
    ps_dir = Path(output_dir) / "purescript"
    if not ps_dir.is_dir():
        return {"total_bytes": 0, "file_count": 0, "max_file_bytes": 0, "max_file_name": "", "top_files": []}
    files = []
    for p in sorted(ps_dir.rglob("*.go")):
        if p.is_file():
            files.append((p.stat().st_size, str(p.relative_to(ps_dir))))
    total = sum(sz for sz, _ in files)
    files.sort(reverse=True)
    max_sz, max_name = files[0] if files else (0, "")
    return {
        "total_bytes": total,
        "file_count": len(files),
        "max_file_bytes": max_sz,
        "max_file_name": max_name,
        "top_files": [{"file": name, "bytes": sz} for sz, name in files[:5]],
    }


def _run_cmd(cmd, cwd, env, timeout=300):
    t0 = time.monotonic()
    res = subprocess.run(
        list(map(str, cmd)),
        cwd=cwd,
        env=env,
        capture_output=True,
        text=True,
        timeout=timeout,
    )
    elapsed_s = time.monotonic() - t0
    if res.returncode != 0:
        tail_out = (res.stdout or "")[-2500:]
        tail_err = (res.stderr or "")[-2500:]
        raise RuntimeError(
            f"Command failed (exit {res.returncode}, {elapsed_s:.2f}s): {' '.join(map(str, cmd))}\n"
            f"--- stdout ---\n{tail_out}\n--- stderr ---\n{tail_err}"
        )
    return elapsed_s, res.stdout, res.stderr


def prepare_go_workspace(work_dir, lib_root, spago_cache_dir=None):
    """Prepare an isolated AppWip (143 cases) PureScript + Go benchmark workspace."""
    work_dir = Path(work_dir)
    if work_dir.exists():
        shutil.rmtree(work_dir)
    work_dir.mkdir(parents=True)

    copy_suite_sources(work_dir / "src")
    (work_dir / "src/AppWip.purs").write_text(
        generate_suite_module(all_cases(), module_name="AppWip", mode="pure")
    )

    lib_root = Path(lib_root).resolve()
    raw_yaml = (ROOT / "run/bak/go/spago.go.yaml").read_text()

    def rewrite_path(match):
        rel = match.group(2)
        pkg_dir_name = Path(rel).name
        candidate = lib_root / pkg_dir_name
        if not candidate.is_dir():
            fallback = (ROOT / rel).resolve()
            if fallback.is_dir():
                candidate = fallback
            elif pkg_dir_name == "purust-float32" and (ROOT / "src/scaling/support/Data/Float32.purs").is_file():
                vendored = work_dir / ".vendored-float32"
                src_data = vendored / "src/Data"
                src_data.mkdir(parents=True, exist_ok=True)
                (vendored / "spago.yaml").write_text("package:\n  name: float32\n  dependencies:\n    - prelude\n")
                for fn in ("Float32.purs", "Float32.go", "Float32.js", "Float32.rs"):
                    src_f = ROOT / "src/scaling/support/Data" / fn
                    if src_f.is_file():
                        shutil.copy2(src_f, src_data / fn)
                candidate = vendored
            else:
                raise RuntimeError(f"Missing Go library checkout {pkg_dir_name} under {lib_root}")
        return match.group(1) + json.dumps(str(candidate))

    config = re.sub(r'(?m)^(\s*path:\s*)"([^"\n]+)"', rewrite_path, raw_yaml)
    config = suite_config(config)
    (work_dir / "spago.yaml").write_text(config)

    # Reuse local .spago cache if compatible, otherwise fetch cleanly via spago.
    reused_cache = False
    candidates = []
    if spago_cache_dir:
        candidates.append(Path(spago_cache_dir))
    candidates.append(ROOT / "run/bak/go/modes/pure-wip-included")
    for src_dir in candidates:
        spago_p = src_dir / ".spago/p"
        if spago_p.is_dir():
            shutil.copytree(src_dir / ".spago", work_dir / ".spago", symlinks=True)
            reused_cache = True
            break

    env = dict(os.environ, GOWORK="off")
    if not reused_cache or not (work_dir / "spago.lock").is_file():
        _run_cmd(["spago", "fetch"], work_dir, env, timeout=240)
    return work_dir


def build_gopurs_suite(work_dir, compiler, out_dir, binary_path, dev=False, clean_output=True, env=None, calibrator=None):
    """Build AppWip with gopurs + go build, measuring backend phases and Go link time separately."""
    out_dir = Path(out_dir)
    binary_path = Path(binary_path)
    if clean_output and out_dir.exists():
        shutil.rmtree(out_dir)
    build_env = dict(os.environ if env is None else env, GOWORK="off")

    p_before = calibrator.run_probe() if calibrator is not None else None

    cmd = [str(compiler), "--spago", "--main", "AppWip", "--output", str(out_dir)]
    if dev:
        cmd.append("--dev")
    backend_s, out, err = _run_cmd(cmd, work_dir, build_env, timeout=300)
    phases = parse_gopurs_phases(out + "\n" + err)

    go_flags = ["-gcflags=gopurs/output/...=-N -l"] if dev else []
    go_cmd = ["go", "build", *go_flags, "-pgo=off", "-o", str(binary_path), "./main"]
    go_build_s, _, _ = _run_cmd(go_cmd, out_dir, build_env, timeout=300)

    p_after = calibrator.run_probe() if calibrator is not None else None
    probe_mid_ms = None
    backend_norm = None
    total_norm = None
    if p_before is not None and p_after is not None:
        probe_mid_ms = round(0.5 * (float(p_before["composite_ms"]) + float(p_after["composite_ms"])), 4)
        if probe_mid_ms > 0:
            backend_norm = round((backend_s * 1000.0) / probe_mid_ms, 4)
            total_norm = round(((backend_s + go_build_s) * 1000.0) / probe_mid_ms, 4)

    return {
        "backend_wall_s": round(backend_s, 4),
        "go_build_wall_s": round(go_build_s, 4),
        "total_wall_s": round(backend_s + go_build_s, 4),
        "probe_mid_ms": probe_mid_ms,
        "backend_norm_ratio": backend_norm,
        "total_norm_ratio": total_norm,
        "phases": phases,
        "code_size": measure_emitted_go_size(out_dir),
    }


def run_suite_once(binary_path, cwd, memstats=True, env=None):
    """Run AppWip once, validating all 143 oracles and optionally parsing POLYPURS_MEMSTATS."""
    run_env = dict(os.environ if env is None else env, GOGC="800", GOMAXPROCS="1", GOWORK="off")
    if memstats:
        run_env["POLYPURS_MEMSTATS"] = "1"
    else:
        run_env.pop("POLYPURS_MEMSTATS", None)
    wall_s, stdout, stderr = _run_cmd([str(binary_path)], cwd, run_env, timeout=300)
    checked = validate_cases_output(stdout, all_cases(), mode="pure", selection="wip-included")
    all_labels = checked["labels"]
    all_times = checked["times_us"]
    allocs = None
    if memstats:
        parsed = parse_memstats_stderr(stderr, len(all_labels))
        allocs = dict(zip(all_labels, parsed))
    return {
        "wall_s": round(wall_s, 4),
        "labels": all_labels,
        "times_us": dict(zip(all_labels, all_times)),
        "total_ms": sum(all_times) / 1000.0,
        "allocations": allocs,
    }


def aggregate_suite_runs(runs):
    """Aggregate N suite runs by per-benchmark median time and median allocation."""
    labels = runs[0]["labels"]
    times = {
        lbl: statistics.median(r["times_us"][lbl] for r in runs)
        for lbl in labels
    }
    alloc_runs = [r for r in runs if r["allocations"] is not None]
    allocs = None
    if alloc_runs:
        allocs = {
            lbl: {
                "bytes_per_op": int(statistics.median(r["allocations"][lbl]["bytes_per_op"] for r in alloc_runs)),
                "allocs_per_op": int(statistics.median(r["allocations"][lbl]["allocs_per_op"] for r in alloc_runs)),
            }
            for lbl in labels
        }
    return {
        "runs": len(runs),
        "labels": labels,
        "times_us": times,
        "total_ms": sum(times.values()) / 1000.0,
        "per_run_totals_ms": [round(r["total_ms"], 4) for r in runs],
        "allocations": allocs,
    }


def compile_and_run_c_macro40(work_dir, runs=1):
    """Compile and run bin/benchmark/c-reference/macro40.c on the exact same runner."""
    src = ROOT / "bin/benchmark/c-reference/macro40.c"
    if not src.is_file():
        raise RuntimeError(f"Missing C11 reference source: {src}")
    cc = shutil.which("clang") or shutil.which("gcc") or shutil.which("cc")
    if not cc:
        raise RuntimeError("No C compiler (clang/gcc/cc) found for same-runner C11 normalization")
    binary = Path(work_dir) / "macro40_c"
    env = dict(os.environ)
    _run_cmd([cc, "-O3", "-std=gnu11", "-o", str(binary), str(src), "-lm"], work_dir, env, timeout=120)

    expected_map = {c["label"]: int(c["value"]) for c in all_cases()}
    samples = []
    for _ in range(runs):
        _, stdout, _ = _run_cmd([str(binary)], work_dir, env, timeout=120)
        data = json.loads(stdout)
        for lbl, entry in data.items():
            if lbl not in expected_map or int(entry["oracle"]) != expected_map[lbl]:
                raise RuntimeError(f"C11 macro40 oracle mismatch on {lbl}: {entry}")
        samples.append({lbl: float(entry["us"]) for lbl, entry in data.items()})
    labels = sorted(samples[0].keys())
    return {lbl: statistics.median(s[lbl] for s in samples) for lbl in labels}


def compute_macro40_c_stats(go_times_us, c_times_us):
    """Compute per-case and aggregate gopurs/C11 ratios over the 40 algorithmic macros."""
    per_case = {}
    ratios = []
    for lbl, c_us in sorted(c_times_us.items()):
        if lbl in go_times_us and c_us > 0:
            r = go_times_us[lbl] / c_us
            per_case[lbl] = round(r, 4)
            ratios.append(r)
    if not ratios:
        return None
    return {
        "count": len(ratios),
        "G_over_C": round(math.exp(statistics.fmean(math.log(r) for r in ratios)), 4),
        "mu_over_C": round(statistics.fmean(ratios), 4),
        "Q2_over_C": round(statistics.median(ratios), 4),
        "Q4_over_C": round(max(ratios), 4),
        "Q4_case": max(per_case.items(), key=lambda kv: kv[1])[0],
        "per_case": per_case,
    }


def compute_ab_comparison(base_report, head_report):
    """Compute head/base ratios for compile times and all 143 runtime cases."""
    compile_ab = {}
    for key in ["release_backend_s", "release_total_s", "dev_backend_s", "dev_total_s"]:
        b = base_report["compile"].get(key)
        h = head_report["compile"].get(key)
        if b and h and b > 0:
            compile_ab[key] = {
                "base_s": b,
                "head_s": h,
                "ratio": round(h / b, 4),
                "delta_s": round(h - b, 4),
            }

    base_t = base_report["runtime"]["times_us"]
    head_t = head_report["runtime"]["times_us"]
    common = [lbl for lbl in head_t if lbl in base_t and base_t[lbl] > 0 and head_t[lbl] > 0]
    ratios = [head_t[lbl] / base_t[lbl] for lbl in common]
    per_case = {
        lbl: {
            "base_us": round(base_t[lbl], 4),
            "head_us": round(head_t[lbl], 4),
            "ratio": round(head_t[lbl] / base_t[lbl], 4),
        }
        for lbl in common
    }
    base_total = sum(base_t[lbl] for lbl in common)
    head_total = sum(head_t[lbl] for lbl in common)
    return {
        "compile": compile_ab,
        "runtime": {
            "count": len(common),
            "G_head_over_base": round(math.exp(statistics.fmean(math.log(r) for r in ratios)), 4),
            "total_ratio": round(head_total / base_total, 4) if base_total > 0 else 1.0,
            "per_case": per_case,
        },
    }


def host_platform_key(host_info):
    """Normalize report['host'] to '<os>-<arch>' (e.g. 'linux-x86_64', 'darwin-arm64')."""
    if not isinstance(host_info, dict):
        return ""
    raw_sys = str(host_info.get("system", "")).lower()
    if raw_sys.startswith("linux"):
        os_name = "linux"
    elif raw_sys.startswith("darwin") or raw_sys.startswith("macos"):
        os_name = "darwin"
    elif raw_sys.startswith("windows"):
        os_name = "windows"
    else:
        os_name = raw_sys.split("-", 1)[0]
    raw_arch = str(host_info.get("machine", "")).lower()
    arch_map = {"amd64": "x86_64", "x86_64": "x86_64", "aarch64": "arm64", "arm64": "arm64"}
    arch_name = arch_map.get(raw_arch, raw_arch)
    return f"{os_name}-{arch_name}" if os_name and arch_name else ""


def select_macro40_baseline(baseline, report):
    """Pick per-host macro40 C-ratio baseline when available, falling back to default."""
    if not baseline:
        return None, ""
    host_key = host_platform_key(report.get("host"))
    by_host = baseline.get("macro40_c_ratios_by_host")
    if isinstance(by_host, dict) and host_key and host_key in by_host:
        return by_host[host_key], host_key
    return baseline.get("macro40_c_ratios"), "default"


def canonical_label(label):
    """Normalize legacy parenthesized/colon benchmark labels to canonical README/cases.json labels."""
    return re.sub(r"\s*\([^)]*\)\s*:?\s*$", "", str(label)).rstrip(":")


def evaluate_guards(report, baseline=None, thresholds=None):
    """Pure guardrail evaluator: returns status ('pass'|'warn'|'fail'), failures, warnings, checks."""
    cfg = dict(DEFAULT_THRESHOLDS)
    if baseline and isinstance(baseline.get("thresholds"), dict):
        cfg.update(baseline["thresholds"])
    if thresholds:
        cfg.update(thresholds)

    failures = []
    warnings = []
    checks = []

    def record(name, ok, detail, warn=False):
        checks.append({"name": name, "status": "fail" if not ok else ("warn" if warn else "pass"), "detail": detail})
        if not ok:
            failures.append(f"{name}: {detail}")
        elif warn:
            warnings.append(f"{name}: {detail}")

    # 1. Warm incremental cache invariant (100% deterministic)
    warm = report.get("compile", {}).get("warm")
    if warm:
        ph = warm.get("phases", {})
        mu_comp = ph.get("mu_compiled", -1)
        emitted = ph.get("emitted", -1)
        optimized = ph.get("optimized", -1)
        reused = ph.get("reused", 0)
        cache_ok = (mu_comp == 0 and emitted == 0 and optimized == 0 and reused > 0)
        record(
            "incremental-cache-reuse",
            cache_ok,
            f"mu_compiled={mu_comp}, optimized={optimized}, emitted={emitted}, reused={reused}",
        )
        warm_s = warm["backend_wall_s"]
        record(
            "compile-warm-backend",
            warm_s <= cfg["compile_warm_backend_max_s"],
            f"{warm_s:.2f}s (limit {cfg['compile_warm_backend_max_s']:.1f}s)",
        )

    # 2. Compile-time circuit breakers & universal-probe normalized compile checks
    ab = report.get("ab")
    ab_has_compile = bool(ab and ab.get("compile"))
    ab_has_runtime = bool(ab and ab.get("runtime"))
    base_comp_norm = (baseline or {}).get("compile_norm") or {}

    rel = report.get("compile", {}).get("release")
    if rel:
        record(
            "compile-release-backend",
            rel["backend_wall_s"] <= cfg["compile_release_backend_max_s"],
            f"{rel['backend_wall_s']:.2f}s (limit {cfg['compile_release_backend_max_s']:.1f}s)",
        )
        record(
            "compile-release-total",
            rel["total_wall_s"] <= cfg["compile_release_total_max_s"],
            f"{rel['total_wall_s']:.2f}s (limit {cfg['compile_release_total_max_s']:.1f}s)",
        )
        if not ab_has_compile and rel.get("backend_norm_ratio") and base_comp_norm.get("release_backend_norm_ratio"):
            b_nr = float(base_comp_norm["release_backend_norm_ratio"])
            c_nr = float(rel["backend_norm_ratio"])
            ratio = c_nr / b_nr
            est_delta_s = (c_nr - b_nr) * float(rel.get("probe_mid_ms") or 0.0) / 1000.0
            record(
                "compile-release-backend-norm",
                not (ratio > cfg["compile_norm_fail_ratio"] and est_delta_s >= cfg["compile_norm_min_delta_s"]),
                f"{c_nr:.1f}x probe vs baseline {b_nr:.1f}x ({ratio:.2f}x, limit {cfg['compile_norm_fail_ratio']:.2f}x)",
                warn=(ratio > cfg["compile_norm_warn_ratio"] and est_delta_s >= cfg["compile_norm_min_delta_s"] * 0.5),
            )
    dev = report.get("compile", {}).get("dev")
    if dev:
        record(
            "compile-dev-backend",
            dev["backend_wall_s"] <= cfg["compile_dev_backend_max_s"],
            f"{dev['backend_wall_s']:.2f}s (limit {cfg['compile_dev_backend_max_s']:.1f}s)",
        )
        record(
            "compile-dev-total",
            dev["total_wall_s"] <= cfg["compile_dev_total_max_s"],
            f"{dev['total_wall_s']:.2f}s (limit {cfg['compile_dev_total_max_s']:.1f}s)",
        )
        if not ab_has_compile and dev.get("backend_norm_ratio") and base_comp_norm.get("dev_backend_norm_ratio"):
            b_nr = float(base_comp_norm["dev_backend_norm_ratio"])
            c_nr = float(dev["backend_norm_ratio"])
            ratio = c_nr / b_nr
            est_delta_s = (c_nr - b_nr) * float(dev.get("probe_mid_ms") or 0.0) / 1000.0
            record(
                "compile-dev-backend-norm",
                not (ratio > cfg["compile_norm_fail_ratio"] and est_delta_s >= cfg["compile_norm_min_delta_s"]),
                f"{c_nr:.1f}x probe vs baseline {b_nr:.1f}x ({ratio:.2f}x, limit {cfg['compile_norm_fail_ratio']:.2f}x)",
                warn=(ratio > cfg["compile_norm_warn_ratio"] and est_delta_s >= cfg["compile_norm_min_delta_s"] * 0.5),
            )

    # 3. Deterministic emitted Go code-size guardrails
    if rel and baseline and baseline.get("code_size"):
        base_sz = baseline["code_size"]
        cur_sz = rel["code_size"]
        if base_sz.get("total_bytes", 0) > 0:
            ratio = cur_sz["total_bytes"] / base_sz["total_bytes"]
            record(
                "emitted-go-total-size",
                ratio <= cfg["code_size_fail_ratio"],
                f"{cur_sz['total_bytes']:,} B vs baseline {base_sz['total_bytes']:,} B ({ratio:.2f}x)",
                warn=(ratio > cfg["code_size_warn_ratio"]),
            )
        if base_sz.get("max_file_bytes", 0) > 0:
            max_ratio = cur_sz["max_file_bytes"] / base_sz["max_file_bytes"]
            record(
                "emitted-go-max-file-size",
                max_ratio <= cfg["code_size_max_file_fail_ratio"],
                f"{cur_sz['max_file_bytes']:,} B ({cur_sz['max_file_name']}) vs baseline {base_sz['max_file_bytes']:,} B ({max_ratio:.2f}x)",
            )

    # 4. Deterministic allocation guardrails (bytes/op & allocs/op)
    cur_allocs = report.get("runtime", {}).get("allocations")
    base_allocs = (baseline or {}).get("allocations")
    if cur_allocs and base_allocs:
        norm_cur_allocs = {canonical_label(k): v for k, v in cur_allocs.items()}
        total_cur = 0
        total_base = 0
        matched_allocs = 0
        alloc_fails = []
        alloc_warns = []
        for lbl, base_entry in base_allocs.items():
            canon = canonical_label(lbl)
            if canon not in norm_cur_allocs:
                continue
            matched_allocs += 1
            b_bytes = int(base_entry["bytes_per_op"])
            c_bytes = int(norm_cur_allocs[canon]["bytes_per_op"])
            total_base += b_bytes
            total_cur += c_bytes
            if b_bytes == 0:
                if c_bytes > cfg["alloc_zero_max_bytes"]:
                    alloc_fails.append(f"{canon}: 0 -> {c_bytes} B/op")
            else:
                ratio = c_bytes / b_bytes
                delta = c_bytes - b_bytes
                if ratio > cfg["alloc_case_fail_ratio"] and delta > cfg["alloc_case_min_delta_bytes"]:
                    alloc_fails.append(f"{canon}: {b_bytes} -> {c_bytes} B/op ({ratio:.2f}x)")
                elif ratio > cfg["alloc_case_warn_ratio"] and delta > cfg["alloc_case_min_delta_bytes"] // 2:
                    alloc_warns.append(f"{canon}: {b_bytes} -> {c_bytes} B/op ({ratio:.2f}x)")
        if matched_allocs < len(base_allocs):
            alloc_fails.append(
                f"allocation baseline label mismatch: matched {matched_allocs}/{len(base_allocs)} cases"
            )
        if total_base > 0:
            tot_ratio = total_cur / total_base
            record(
                "allocations-total-bytes",
                tot_ratio <= cfg["alloc_total_fail_ratio"],
                f"{total_cur:,} B/op vs baseline {total_base:,} B/op ({tot_ratio:.2f}x)",
                warn=(tot_ratio > cfg["alloc_total_warn_ratio"]),
            )
        record(
            "allocations-per-case",
            len(alloc_fails) == 0,
            f"{len(alloc_fails)} fail(s), {len(alloc_warns)} warning(s) ({matched_allocs}/{len(base_allocs)} cases)"
            + (": " + "; ".join(alloc_fails[:5]) if alloc_fails else (": " + "; ".join(alloc_warns[:5]) if alloc_warns else "")),
            warn=(len(alloc_warns) > 0),
        )

    # 5. Same-runner C11 -O3 normalized macro40 runtime guardrails (Pass 1; superseded by Pass 2 ABBA when run)
    cur_c = report.get("macro40_c_ratios")
    base_c, base_c_host = select_macro40_baseline(baseline, report)
    if cur_c and base_c:
        host_tag = f" [{base_c_host}]" if base_c_host and base_c_host != "default" else ""
        g_lim = base_c["G_over_C"] * cfg["c_ratio_geomean_fail_factor"]
        g_warn = base_c["G_over_C"] * cfg["c_ratio_geomean_warn_factor"]
        record(
            "runtime-macro40-G/C",
            ab_has_runtime or (cur_c["G_over_C"] <= g_lim),
            f"{cur_c['G_over_C']:.2f}x vs baseline {base_c['G_over_C']:.2f}x{host_tag} (limit {g_lim:.2f}x)"
            + (" [decided by Pass 2 ABBA]" if ab_has_runtime and cur_c["G_over_C"] > g_lim else ""),
            warn=(not ab_has_runtime and cur_c["G_over_C"] > g_warn),
        )
        m_lim = base_c["mu_over_C"] * cfg["c_ratio_mean_fail_factor"]
        m_warn = base_c["mu_over_C"] * cfg["c_ratio_mean_warn_factor"]
        record(
            "runtime-macro40-mu/C",
            ab_has_runtime or (cur_c["mu_over_C"] <= m_lim),
            f"{cur_c['mu_over_C']:.2f}x vs baseline {base_c['mu_over_C']:.2f}x{host_tag} (limit {m_lim:.2f}x)"
            + (" [decided by Pass 2 ABBA]" if ab_has_runtime and cur_c["mu_over_C"] > m_lim else ""),
            warn=(not ab_has_runtime and cur_c["mu_over_C"] > m_warn),
        )
        q4_lim = max(base_c["Q4_over_C"] * cfg["c_ratio_q4_fail_factor"], cfg["c_ratio_q4_min_floor"])
        record(
            "runtime-macro40-Q4/C",
            ab_has_runtime or (cur_c["Q4_over_C"] <= q4_lim),
            f"{cur_c['Q4_over_C']:.2f}x ({cur_c['Q4_case']}) vs limit {q4_lim:.2f}x",
        )
        case_fails = []
        case_warns = []
        cur_times = report.get("runtime", {}).get("times_us", {})
        for lbl, b_r in base_c.get("per_case", {}).items():
            if lbl not in cur_c.get("per_case", {}) or b_r <= 0:
                continue
            if cur_times.get(lbl, 0.0) < cfg["c_ratio_case_min_us"]:
                continue
            c_r = cur_c["per_case"][lbl]
            factor = c_r / b_r
            if factor > cfg["c_ratio_case_fail_factor"]:
                case_fails.append(f"{lbl}: {b_r:.2f}x -> {c_r:.2f}x C ({factor:.2f}x)")
            elif factor > cfg["c_ratio_case_warn_factor"]:
                case_warns.append(f"{lbl}: {b_r:.2f}x -> {c_r:.2f}x C ({factor:.2f}x)")
        record(
            "runtime-macro40-per-case",
            ab_has_runtime or (len(case_fails) == 0),
            f"{len(case_fails)} fail(s), {len(case_warns)} warning(s)"
            + (": " + "; ".join(case_fails[:5]) if case_fails else (": " + "; ".join(case_warns[:5]) if case_warns else "")),
            warn=(not ab_has_runtime and len(case_warns) > 0),
        )

    # 6. Same-runner paired interleaved ABBA guardrails (head vs base compiler)
    if ab:
        for key, item in ab.get("compile", {}).items():
            if not key.endswith("_backend_s"):
                continue
            ok = not (item["ratio"] > cfg["ab_compile_fail_ratio"] and item["delta_s"] >= cfg["ab_compile_min_delta_s"])
            warn = item["ratio"] > cfg["ab_compile_warn_ratio"] and item["delta_s"] >= cfg["ab_compile_min_delta_s"] * 0.5
            record(
                f"ab-compile-{key}",
                ok,
                f"{item['head_s']:.2f}s vs base {item['base_s']:.2f}s ({item['ratio']:.2f}x, {item['delta_s']:+.2f}s)",
                warn=warn,
            )
        ab_rt = ab.get("runtime", {})
        if ab_rt:
            g_ab = ab_rt["G_head_over_base"]
            record(
                "ab-runtime-geomean",
                g_ab <= cfg["ab_runtime_geomean_fail_ratio"],
                f"G(head/base) = {g_ab:.3f}x (limit {cfg['ab_runtime_geomean_fail_ratio']:.2f}x)",
                warn=(g_ab > cfg["ab_runtime_geomean_warn_ratio"]),
            )
            t_ab = ab_rt["total_ratio"]
            record(
                "ab-runtime-total",
                t_ab <= cfg["ab_runtime_total_fail_ratio"],
                f"Total(head/base) = {t_ab:.3f}x (limit {cfg['ab_runtime_total_fail_ratio']:.2f}x)",
                warn=(t_ab > cfg["ab_runtime_total_warn_ratio"]),
            )
            ab_fails = []
            ab_warns = []
            for lbl, item in ab_rt.get("per_case", {}).items():
                if item["base_us"] < cfg["ab_runtime_case_min_us"]:
                    continue
                if item["ratio"] > cfg["ab_runtime_case_fail_ratio"]:
                    ab_fails.append(f"{lbl}: {item['base_us']:.2f} -> {item['head_us']:.2f} us ({item['ratio']:.2f}x)")
                elif item["ratio"] > cfg["ab_runtime_case_warn_ratio"]:
                    ab_warns.append(f"{lbl}: {item['base_us']:.2f} -> {item['head_us']:.2f} us ({item['ratio']:.2f}x)")
            record(
                "ab-runtime-per-case",
                len(ab_fails) == 0,
                f"{len(ab_fails)} fail(s), {len(ab_warns)} warning(s)"
                + (": " + "; ".join(ab_fails[:5]) if ab_fails else (": " + "; ".join(ab_warns[:5]) if ab_warns else "")),
                warn=(len(ab_warns) > 0),
            )

    status = "fail" if failures else ("warn" if warnings else "pass")
    return {"status": status, "failures": failures, "warnings": warnings, "checks": checks}


def render_markdown_summary(report, evaluation, baseline=None):
    """Render a concise GitHub Actions summary table for compile, runtime, and allocations."""
    badge = {"pass": "PASS", "warn": "WARN", "fail": "FAIL"}[evaluation["status"]]
    lines = [f"## polypurs Benchmark & Compile Guard: **{badge}**", ""]
    up = report.get("universal_probe")
    if up:
        lines.append(
            f"- **Universal Runner Probe (`{up.get('kind', '?')}`):** "
            f"cpu=`{up.get('cpu_ms', 0):.2f} ms`, mem=`{up.get('mem_ms', 0):.2f} ms`, "
            f"composite=`{up.get('composite_ms', 0):.2f} ms`"
        )
        lines.append("")

    comp = report.get("compile", {})
    rel = comp.get("release", {})
    warm = comp.get("warm", {})
    dev = comp.get("dev", {})
    lines.append("### Compile Time (`AppWip`, 143 benchmarks)")
    lines.append("| Profile | Backend | `go build` | Total | Cache / Emitted Go |")
    lines.append("| --- | ---: | ---: | ---: | --- |")
    if rel:
        sz = rel.get("code_size", {})
        lines.append(
            f"| Release (cold) | {rel['backend_wall_s']:.2f}s | {rel['go_build_wall_s']:.2f}s | **{rel['total_wall_s']:.2f}s** | "
            f"{sz.get('total_bytes', 0) / 1024:.0f} KiB ({sz.get('file_count', 0)} files, max `{sz.get('max_file_name', '')}` {sz.get('max_file_bytes', 0) / 1024:.0f} KiB) |"
        )
    if warm:
        ph = warm.get("phases", {})
        lines.append(
            f"| Release (warm cache) | {warm['backend_wall_s']:.2f}s | {warm['go_build_wall_s']:.2f}s | {warm['total_wall_s']:.2f}s | "
            f"mu cached={ph.get('mu_cached', '?')}, reused={ph.get('reused', '?')}, emitted={ph.get('emitted', '?')} |"
        )
    if dev:
        lines.append(
            f"| `--dev` (cold) | {dev['backend_wall_s']:.2f}s | {dev['go_build_wall_s']:.2f}s | {dev['total_wall_s']:.2f}s | "
            f"`-gcflags=-N -l` |"
        )
    lines.append("")

    rt = report.get("runtime", {})
    c40 = report.get("macro40_c_ratios")
    lines.append("### Runtime & Deterministic Allocations (`AppWip`, 143/143 oracles PASS)")
    summary_parts = [f"- **Suite Total ({rt.get('runs', 1)} runs median):** `{rt.get('total_ms', 0.0):.2f} ms`"]
    if c40:
        summary_parts.append(
            f"- **40 Macros vs same-runner C11 `-O3`:** `G/C = {c40['G_over_C']:.2f}x`, "
            f"`μ/C = {c40['mu_over_C']:.2f}x`, `Q₂/C = {c40['Q2_over_C']:.2f}x`, "
            f"`Q₄/C = {c40['Q4_over_C']:.2f}x` (`{c40['Q4_case']}`)"
        )
    if rt.get("allocations"):
        tot_b = sum(v["bytes_per_op"] for v in rt["allocations"].values())
        tot_a = sum(v["allocs_per_op"] for v in rt["allocations"].values())
        zero_cnt = sum(1 for v in rt["allocations"].values() if v["bytes_per_op"] == 0)
        summary_parts.append(
            f"- **Heap Allocations (`POLYPURS_MEMSTATS=1`):** `{tot_b:,} B/op` total, `{tot_a:,} allocs/op`, `{zero_cnt}/{len(rt['allocations'])}` zero-alloc cases"
        )
    ab = report.get("ab")
    if ab and ab.get("runtime"):
        ab_rt = ab["runtime"]
        summary_parts.append(
            f"- **A/B vs Base Compiler (same runner):** `G(head/base) = {ab_rt['G_head_over_base']:.3f}x`, "
            f"`Total(head/base) = {ab_rt['total_ratio']:.3f}x`"
        )
    lines.extend(summary_parts)
    lines.append("")

    lines.append("### Guardrail Checks")
    lines.append("| Check | Status | Detail |")
    lines.append("| --- | --- | --- |")
    for chk in evaluation["checks"]:
        lines.append(f"| `{chk['name']}` | **{chk['status'].upper()}** | {chk['detail']} |")
    lines.append("")

    if evaluation["failures"]:
        lines.append("### Failures")
        for item in evaluation["failures"]:
            lines.append(f"- {item}")
        lines.append("")
    if evaluation["warnings"]:
        lines.append("### Warnings")
        for item in evaluation["warnings"]:
            lines.append(f"- {item}")
        lines.append("")

    return "\n".join(lines)


def build_baseline_payload(report):
    """Extract a clean, machine-portable baseline JSON from a validated guard run."""
    rel = report["compile"]["release"]
    dev = report["compile"].get("dev") or {}
    return {
        "schema": 1,
        "generated_at_utc": report["created_at_utc"],
        "polypurs_rev": report.get("polypurs_rev", ""),
        "compiler_version": report.get("compiler_version", ""),
        "universal_probe": report.get("universal_probe"),
        "compile_norm": {
            "release_backend_norm_ratio": rel.get("backend_norm_ratio"),
            "release_total_norm_ratio": rel.get("total_norm_ratio"),
            "dev_backend_norm_ratio": dev.get("backend_norm_ratio"),
            "dev_total_norm_ratio": dev.get("total_norm_ratio"),
        },
        "code_size": rel["code_size"],
        "allocations": report["runtime"]["allocations"],
        "macro40_c_ratios": report.get("macro40_c_ratios"),
        "thresholds": DEFAULT_THRESHOLDS,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--backend", choices=["go"], default="go")
    parser.add_argument("--compiler", type=Path, required=True, help="Candidate compiler binary (e.g. gopurs-native)")
    parser.add_argument("--base-compiler", type=Path, help="Optional base compiler binary for same-runner paired ABBA comparison")
    parser.add_argument("--ab-on-alert", action="store_true", help="Only run Pass-2 paired ABBA with --base-compiler when Pass-1 crosses a warn/fail threshold")
    parser.add_argument("--lib-root", type=Path, help="Directory containing gopurs-* library checkouts")
    parser.add_argument("--spago-cache", type=Path, help="Optional directory containing a pre-populated .spago/p cache")
    parser.add_argument("--baseline", type=Path, help="Baseline JSON for deterministic alloc, code-size, and C-ratio checks")
    parser.add_argument("--runs", type=int, default=2, help="Number of AppWip timing runs (median per row; default 2)")
    parser.add_argument("--skip-c-ref", action="store_true", help="Skip compiling/running same-runner C11 macro40 reference")
    parser.add_argument("--skip-dev-run", action="store_true", help="Build --dev AppWip (compile check) without executing it")
    parser.add_argument("--warn-only", action="store_true", help="Do not fail exit code on threshold regressions (still fails on build/oracle errors)")
    parser.add_argument("--report", type=Path, help="Write complete JSON report to this path")
    parser.add_argument("--markdown", type=Path, help="Write Markdown summary to this path (e.g. $GITHUB_STEP_SUMMARY)")
    parser.add_argument("--write-baseline", type=Path, help="Write a fresh baseline JSON from this run")
    parser.add_argument("--keep-workspace", action="store_true")
    args = parser.parse_args()

    compiler = args.compiler.resolve()
    if not compiler.is_file():
        raise RuntimeError(f"Compiler binary not found: {compiler}")
    base_compiler = args.base_compiler.resolve() if args.base_compiler else None
    if base_compiler and not base_compiler.is_file():
        raise RuntimeError(f"Base compiler binary not found: {base_compiler}")

    lib_root = args.lib_root.resolve() if args.lib_root else (ROOT.parent / "gopurs")
    baseline = json.loads(args.baseline.read_text()) if args.baseline and args.baseline.is_file() else None

    compiler_ver = subprocess.check_output([str(compiler), "--version"], text=True).strip()
    polypurs_rev = ""
    try:
        polypurs_rev = subprocess.check_output(["git", "-C", str(ROOT), "rev-parse", "HEAD"], text=True).strip()
    except Exception:
        pass

    work = Path(tempfile.mkdtemp(prefix="polypurs-ci-guard-"))
    cal = UniversalCalibrator(cache_dir=work / "cal")
    try:
        print(f"[ci-guard] workspace: {work}", flush=True)
        init_probe = cal.run_probe()
        print(
            f"[ci-guard] universal probe ({init_probe['kind']}): "
            f"cpu={init_probe['cpu_ms']:.2f}ms mem={init_probe['mem_ms']:.2f}ms "
            f"composite={init_probe['composite_ms']:.2f}ms",
            flush=True,
        )
        head_ws = prepare_go_workspace(work / "head", lib_root, spago_cache_dir=args.spago_cache)

        print("[ci-guard] building AppWip (release cold)...", flush=True)
        rel_out = head_ws / "output-release"
        rel_bin = head_ws / "appwip-release"
        rel_build = build_gopurs_suite(head_ws, compiler, rel_out, rel_bin, dev=False, clean_output=True, calibrator=cal)

        print("[ci-guard] building AppWip (release warm cache)...", flush=True)
        warm_build = build_gopurs_suite(head_ws, compiler, rel_out, rel_bin, dev=False, clean_output=False, calibrator=cal)

        print("[ci-guard] building AppWip (--dev cold)...", flush=True)
        dev_out = head_ws / "output-dev"
        dev_bin = head_ws / "appwip-dev"
        dev_build = build_gopurs_suite(head_ws, compiler, dev_out, dev_bin, dev=True, clean_output=True, calibrator=cal)

        dev_run = None
        if not args.skip_dev_run:
            print("[ci-guard] validating AppWip (--dev oracles)...", flush=True)
            dev_run = run_suite_once(dev_bin, head_ws, memstats=False)

        c_macro40 = None
        if not args.skip_c_ref:
            print("[ci-guard] compiling & running same-runner C11 macro40 reference...", flush=True)
            c_macro40 = compile_and_run_c_macro40(work, runs=1)

        def run_paired_abba(existing_head_runs=None):
            print(f"[ci-guard] preparing paired interleaved ABBA base compiler: {base_compiler}", flush=True)
            base_ws = prepare_go_workspace(work / "base", lib_root, spago_cache_dir=args.spago_cache)
            base_rel_build = build_gopurs_suite(
                base_ws, base_compiler, base_ws / "output-release", base_ws / "appwip-release",
                dev=False, clean_output=True, calibrator=cal,
            )
            base_dev_build = build_gopurs_suite(
                base_ws, base_compiler, base_ws / "output-dev", base_ws / "appwip-dev",
                dev=True, clean_output=True, calibrator=cal,
            )
            ab_pairs = max(args.runs, 4) if args.ab_on_alert else args.runs
            base_runs = []
            paired_head_runs = []
            for rep in range(1, ab_pairs + 1):
                if rep % 2 == 1:
                    print(f"[ci-guard] paired ABBA pair {rep}/{ab_pairs} (base -> head)...", flush=True)
                    base_runs.append(run_suite_once(base_ws / "appwip-release", base_ws, memstats=(rep == 1)))
                    paired_head_runs.append(run_suite_once(rel_bin, head_ws, memstats=(rep == 1)))
                else:
                    print(f"[ci-guard] paired ABBA pair {rep}/{ab_pairs} (head -> base)...", flush=True)
                    paired_head_runs.append(run_suite_once(rel_bin, head_ws, memstats=False))
                    base_runs.append(run_suite_once(base_ws / "appwip-release", base_ws, memstats=False))
            base_agg = aggregate_suite_runs(base_runs)
            head_agg_ab = aggregate_suite_runs(paired_head_runs)
            ab_cmp = compute_ab_comparison(
                {
                    "compile": {
                        "release_backend_s": base_rel_build["backend_wall_s"],
                        "release_total_s": base_rel_build["total_wall_s"],
                        "dev_backend_s": base_dev_build["backend_wall_s"],
                        "dev_total_s": base_dev_build["total_wall_s"],
                    },
                    "runtime": base_agg,
                },
                {
                    "compile": {
                        "release_backend_s": rel_build["backend_wall_s"],
                        "release_total_s": rel_build["total_wall_s"],
                        "dev_backend_s": dev_build["backend_wall_s"],
                        "dev_total_s": dev_build["total_wall_s"],
                    },
                    "runtime": head_agg_ab,
                },
            )
            return head_agg_ab, ab_cmp

        ab_result = None
        head_runs = []
        if base_compiler and not args.ab_on_alert:
            head_agg, ab_result = run_paired_abba()
        else:
            for rep in range(1, args.runs + 1):
                print(f"[ci-guard] running AppWip release {rep}/{args.runs}...", flush=True)
                p0 = cal.run_probe()
                r = run_suite_once(rel_bin, head_ws, memstats=True)
                p1 = cal.run_probe()
                r["probe_mid_ms"] = round(0.5 * (float(p0["composite_ms"]) + float(p1["composite_ms"])), 4)
                head_runs.append(r)
            head_agg = aggregate_suite_runs(head_runs)
            if head_runs and head_runs[0].get("probe_mid_ms"):
                med_probe = statistics.median(r["probe_mid_ms"] for r in head_runs)
                head_agg["probe_mid_ms"] = round(med_probe, 4)
                head_agg["total_norm_ratio"] = round(head_agg["total_ms"] / max(med_probe, 1e-6), 4)

        macro40_stats = compute_macro40_c_stats(head_agg["times_us"], c_macro40) if c_macro40 else None

        report = {
            "schema": 1,
            "created_at_utc": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
            "backend": args.backend,
            "compiler": str(compiler),
            "compiler_version": compiler_ver,
            "polypurs_rev": polypurs_rev,
            "universal_probe": init_probe,
            "host": {
                "system": platform.platform(),
                "machine": platform.machine(),
                "cpus": os.cpu_count(),
            },
            "compile": {
                "release": rel_build,
                "warm": warm_build,
                "dev": dev_build,
            },
            "runtime": head_agg,
            "dev_runtime_wall_s": dev_run["wall_s"] if dev_run else None,
            "macro40_c_us": c_macro40,
            "macro40_c_ratios": macro40_stats,
            "ab": ab_result,
        }

        evaluation = evaluate_guards(report, baseline=baseline)

        # Conditional Pass-2 paired ABBA escalation when --ab-on-alert and Pass-1 raised a timing alert
        if base_compiler and args.ab_on_alert and evaluation["status"] in ("warn", "fail"):
            timing_alert = any(
                c["status"] in ("warn", "fail")
                and (c["name"].startswith("runtime-macro40") or c["name"].startswith("compile-"))
                for c in evaluation["checks"]
            )
            if timing_alert:
                print("[ci-guard] Pass-1 timing alert detected; escalating to Pass-2 paired interleaved ABBA...", flush=True)
                head_agg_ab, ab_result = run_paired_abba()
                report["runtime"] = head_agg_ab
                report["macro40_c_ratios"] = compute_macro40_c_stats(head_agg_ab["times_us"], c_macro40) if c_macro40 else None
                report["ab"] = ab_result
                evaluation = evaluate_guards(report, baseline=baseline)

        report["evaluation"] = evaluation
        summary_md = render_markdown_summary(report, evaluation, baseline=baseline)

        if args.report:
            args.report.parent.mkdir(parents=True, exist_ok=True)
            args.report.write_text(json.dumps(report, indent=2) + "\n")
        if args.markdown:
            args.markdown.parent.mkdir(parents=True, exist_ok=True)
            with args.markdown.open("a") as f:
                f.write(summary_md + "\n")
        if args.write_baseline:
            args.write_baseline.parent.mkdir(parents=True, exist_ok=True)
            args.write_baseline.write_text(json.dumps(build_baseline_payload(report), indent=2) + "\n")

        print("\n" + summary_md, flush=True)
        if evaluation["status"] == "fail" and not args.warn_only:
            sys.exit(1)
    finally:
        cal.close()
        if not args.keep_workspace:
            shutil.rmtree(work, ignore_errors=True)


if __name__ == "__main__":
    main()
