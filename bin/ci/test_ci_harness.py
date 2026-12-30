#!/usr/bin/env python3
"""Unit tests for polypurs/bin/ci (readme_manifest.py + calibrator.py)."""

import json
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

sys.dont_write_bytecode = True

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(HERE))

from calibrator import (  # noqa: E402
    DEFAULT_THRESHOLDS,
    UniversalCalibrator,
    evaluate_metric,
    run_paired_ab,
)
from readme_manifest import (  # noqa: E402
    ALL_BACKENDS,
    assign_shards,
    build_manifest,
)


class ReadmeManifestTests(unittest.TestCase):
    def test_all_backends_sync_ok(self):
        for bk in ALL_BACKENDS:
            m = build_manifest(bk)
            self.assertTrue(m["sync_ok"], f"Backend {bk} out of sync: unmapped={m['unmapped']} missing={m['missing_paths']}")
            self.assertGreater(m["target_count"], 0, f"Backend {bk} should have at least 1 target")

    def test_haskell_rewrites_present_for_purust_gopurs_purjs(self):
        expected_haskell = {
            "rewrite:purs-pandoc",
            "rewrite:purs-dhall",
            "rewrite:purs-hadolint",
            "rewrite:purs-salmon",
        }
        for bk in ("purust", "gopurs", "purjs"):
            m = build_manifest(bk)
            ids = {t["id"] for t in m["targets"]}
            self.assertTrue(expected_haskell.issubset(ids), f"{bk} missing Haskell rewrites: {expected_haskell - ids}")

    def test_core_extra_present_for_all_five_active_backends(self):
        expected_extra = {"core:array-indexing", "core:json-decoding", "core:json-typed-ast"}
        for bk in ("purust", "gopurs", "purjs", "phpurs", "pypurs"):
            m = build_manifest(bk)
            ids = {t["id"] for t in m["targets"]}
            self.assertTrue(expected_extra.issubset(ids), f"{bk} missing core-extra: {expected_extra - ids}")

    def test_pypurs_respects_unmeasured_parallelism(self):
        m = build_manifest("pypurs")
        ext = next(t for t in m["targets"] if t["id"] == "extended:app-x")
        self.assertNotIn("Parallelism", ext["measured_extended_items"])
        self.assertEqual(len(ext["measured_extended_items"]), 4)

    def test_sync_check_fails_when_new_rewrite_added_to_readme(self):
        readme = (ROOT / "README.md").read_text(encoding="utf-8")
        anchor = "### Compilation times..."
        self.assertIn(anchor, readme)
        idx = readme.index(anchor)
        snippet = (
            "\n#### From Zig\n\n"
            "Tool | Hand-written Zig | Hand-written PureScript<br>↓<br>[purust](https://github.com/0x000000000000000000001/purust)<br>↓<br>Rust\n"
            "--- | --- | ---\n"
            "[zig/zls](https://github.com/zigtools/zls) ([rewrite](rewrites/purs-zls)) | 10.00 ms | 12.00 ms\n\n"
        )
        injected = readme[:idx] + snippet + readme[idx:]
        with tempfile.TemporaryDirectory() as td:
            fake_readme = Path(td) / "README.md"
            fake_readme.write_text(injected, encoding="utf-8")
            m = build_manifest("purust", readme_path=fake_readme)
            self.assertFalse(m["sync_ok"], "Expected sync_ok=False when unmapped rewrite is added to README")
            self.assertTrue(any("purs-zls" in u["label"] for u in m["unmapped"]), m["unmapped"])

    def test_sync_check_ignores_todo_rewrite_rows(self):
        readme = (ROOT / "README.md").read_text(encoding="utf-8")
        anchor = "### Compilation times..."
        self.assertIn(anchor, readme)
        idx = readme.index(anchor)
        snippet = (
            "\n#### From Zig\n\n"
            "Tool | Hand-written Zig | Hand-written PureScript<br>↓<br>[purust](https://github.com/0x000000000000000000001/purust)<br>↓<br>Rust\n"
            "--- | --- | ---\n"
            "[zig/zls](https://github.com/zigtools/zls) | (TODO) | (TODO)\n\n"
        )
        injected = readme[:idx] + snippet + readme[idx:]
        with tempfile.TemporaryDirectory() as td:
            fake_readme = Path(td) / "README.md"
            fake_readme.write_text(injected, encoding="utf-8")
            m = build_manifest("purust", readme_path=fake_readme)
            self.assertTrue(m["sync_ok"], f"TODO rows should not fail sync: {m['unmapped']}")

    def test_sync_check_fails_when_new_core_benchmark_added_to_readme(self):
        readme = (ROOT / "README.md").read_text(encoding="utf-8")
        marker = "[crypto/sha3-256](src/core/Test/CryptoSha3256/CryptoSha3256.purs)"
        self.assertIn(marker, readme)
        injected = readme.replace(
            marker + " | 10.00 μs",
            marker + " | 10.00 μs",
            1,
        )
        # Insert a brand-new row right after the first AST Evaluation row in Core/Rust
        rust_idx = readme.index("#### Rust")
        ast_idx = readme.index("[AST Evaluation](src/core/Test/AstTree/AstTree.purs)", rust_idx)
        eol = readme.index("\n", ast_idx)
        injected = (
            readme[: eol + 1]
            + "[brand/new-core](src/core/Test/BrandNew/BrandNew.purs) | 1.23 \u03bcs | - | - | - | - |\n"
            + readme[eol + 1 :]
        )
        with tempfile.TemporaryDirectory() as td:
            fake_readme = Path(td) / "README.md"
            fake_readme.write_text(injected, encoding="utf-8")
            m = build_manifest("purust", readme_path=fake_readme)
            self.assertFalse(m["sync_ok"])
            self.assertTrue(any("brand/new-core" in u["label"] for u in m["unmapped"]))

    def test_sharding_covers_every_target_exactly_once(self):
        m = build_manifest("purust")
        rws = [t for t in m["targets"] if t["category"] == "rewrites"]
        shards = assign_shards(rws, 3)
        flat = [t["id"] for b in shards for t in b]
        self.assertEqual(sorted(flat), sorted(t["id"] for t in rws))
        self.assertEqual(len(flat), len(set(flat)))

    def test_oracles_json_covers_every_registered_target(self):
        from readme_manifest import TARGET_REGISTRY
        oracles = json.loads((HERE / "oracles.json").read_text(encoding="utf-8"))
        # Every registered target except self-validating core:app-wip and deduplicated scaling:bend2
        required = set(TARGET_REGISTRY.keys()) - {"core:app-wip", "scaling:bend2"}
        missing = required - set(oracles.keys())
        self.assertEqual(missing, set(), f"Missing locked oracles in oracles.json: {sorted(missing)}")


class CalibratorTests(unittest.TestCase):
    def test_universal_probe_deterministic_checksums(self):
        cal = UniversalCalibrator()
        try:
            p1 = cal.run_probe()
            p2 = cal.run_probe()
            self.assertEqual(p1["cpu_checksum"], p2["cpu_checksum"])
            self.assertEqual(p1["mem_checksum"], p2["mem_checksum"])
            self.assertGreater(p1["cpu_ms"], 0.0)
            self.assertGreater(p1["mem_ms"], 0.0)
            self.assertGreater(p1["composite_ms"], 0.0)
        finally:
            cal.close()

    def test_layer1_deterministic_thresholds(self):
        # +1% passes, +3% warns, +6% fails
        self.assertEqual(evaluate_metric("x", "alloc", 10100, 10000)["status"], "pass")
        self.assertEqual(evaluate_metric("x", "alloc", 10300, 10000)["status"], "warn")
        self.assertEqual(evaluate_metric("x", "alloc", 10600, 10000)["status"], "fail")
        self.assertEqual(evaluate_metric("x", "code_size", 101000, 100000)["status"], "pass")
        self.assertEqual(evaluate_metric("x", "code_size", 103000, 100000)["status"], "warn")
        self.assertEqual(evaluate_metric("x", "code_size", 106000, 100000)["status"], "fail")

    def test_layer2_pass1_and_pass2_ab_escalation(self):
        # Pass 1: +3% pass, +7% warn (needs_ab=True), +12% fail (needs_ab=True)
        ev_ok = evaluate_metric("rw", "runtime", 1.03, 1.00, raw_delta=1.0)
        self.assertEqual(ev_ok["status"], "pass")
        self.assertFalse(ev_ok["needs_ab"])

        ev_warn = evaluate_metric("rw", "runtime", 1.07, 1.00, raw_delta=2.0)
        self.assertEqual(ev_warn["status"], "warn")
        self.assertTrue(ev_warn["needs_ab"])

        ev_fail = evaluate_metric("rw", "runtime", 1.12, 1.00, raw_delta=3.0)
        self.assertEqual(ev_fail["status"], "fail")
        self.assertTrue(ev_fail["needs_ab"])

        # Pass 2 ABBA clears a noisy Pass 1 alert when paired ratio is +1.5% (< +5%)
        ev_cleared = evaluate_metric(
            "rw", "runtime", 1.12, 1.00, raw_delta=3.0,
            ab_result={"paired_median_ratio": 1.015, "delta_ms": 0.4},
        )
        self.assertEqual(ev_cleared["status"], "pass")

        # Pass 2 ABBA confirms a real +6% regression (>= +5%)
        ev_confirmed = evaluate_metric(
            "rw", "runtime", 1.07, 1.00, raw_delta=2.0,
            ab_result={"paired_median_ratio": 1.06, "delta_ms": 1.8},
        )
        self.assertEqual(ev_confirmed["status"], "fail")

    def test_paired_ab_runner(self):
        ab = run_paired_ab(lambda: (10.0, "base"), lambda: (10.8, "head"), pairs=5, warmup_pairs=1)
        self.assertAlmostEqual(ab["paired_median_ratio"], 1.08, places=4)
        self.assertEqual(ab["base_payload"], "base")
        self.assertEqual(ab["head_payload"], "head")

    def test_compile_thresholds(self):
        self.assertEqual(evaluate_metric("c", "compile", 1.04, 1.00, raw_delta=400.0)["status"], "pass")
        self.assertEqual(evaluate_metric("c", "compile", 1.08, 1.00, raw_delta=800.0)["status"], "warn")
        self.assertEqual(evaluate_metric("c", "compile", 1.16, 1.00, raw_delta=1600.0)["status"], "fail")

    def test_calibrator_mjs_bridge(self):
        node_code = (
            f"import {{ runUniversalProbe, evaluateMetric, runPairedAB }} from {json.dumps(str(HERE / 'calibrator.mjs'))};"
            "const p = runUniversalProbe({ rounds: 1 });"
            "if (!(p.cpu_ms > 0 && p.mem_ms > 0 && p.composite_ms > 0)) process.exit(2);"
            "const w = evaluateMetric({ name: 't', kind: 'runtime', currentValue: 1.08, baselineValue: 1.0, rawDelta: 5 });"
            "if (w.status !== 'warn' || !w.needsAb) process.exit(3);"
            "const f = evaluateMetric({ name: 't', kind: 'code_size', currentValue: 106000, baselineValue: 100000 });"
            "if (f.status !== 'fail') process.exit(4);"
            "const ab = runPairedAB(() => ({ elapsedMs: 10, payload: 'a' }), () => ({ elapsedMs: 10.6, payload: 'b' }), { pairs: 3, warmupPairs: 0 });"
            "if (Math.abs(ab.pairedMedianRatio - 1.06) > 1e-4) process.exit(5);"
            "console.log('ok');"
        )
        res = subprocess.run(["node", "--input-type=module", "-e", node_code], capture_output=True, text=True, timeout=30)
        self.assertEqual(res.returncode, 0, f"calibrator.mjs failed: {res.stderr or res.stdout}")
        self.assertEqual(res.stdout.strip(), "ok")

    def test_ci_guard_universal_probe_and_ab_precedence(self):
        sys.path.insert(0, str(ROOT / "bin/benchmark"))
        import ci_guard as cg  # noqa: E402
        base = {
            "compile_norm": {"release_backend_norm_ratio": 100.0},
            "macro40_c_ratios": {"G_over_C": 2.0, "mu_over_C": 2.1, "Q4_over_C": 5.0, "per_case": {}},
        }
        # Pass 1 fails when normalized compile increases +20% (> +15%)
        rep_fail = {
            "compile": {"release": {"backend_wall_s": 12.0, "total_wall_s": 15.0, "probe_mid_ms": 50.0, "backend_norm_ratio": 120.0}},
            "runtime": {"times_us": {}},
            "macro40_c_ratios": {"G_over_C": 2.3, "mu_over_C": 2.1, "Q4_over_C": 5.0, "Q4_case": "x", "per_case": {}},
        }
        ev1 = cg.evaluate_guards(rep_fail, baseline=base)
        self.assertEqual(ev1["status"], "fail")
        # Pass 2 ABBA overrides Pass 1 alert when head/base is only +1% (< +5%)
        rep_ab_ok = dict(rep_fail, ab={
            "compile": {"release_backend_s": {"base_s": 11.9, "head_s": 12.0, "ratio": 1.008, "delta_s": 0.1}},
            "runtime": {"G_head_over_base": 1.01, "total_ratio": 1.01, "per_case": {}},
        })
        ev2 = cg.evaluate_guards(rep_ab_ok, baseline=base)
        self.assertEqual(ev2["status"], "pass", ev2)


    def test_cli_help_flags_parse_cleanly(self):
        for script in ("readme_manifest.py", "calibrator.py", "run_suite.py"):
            res = subprocess.run([sys.executable, "-B", str(HERE / script), "--help"], capture_output=True, text=True, timeout=15)
            self.assertEqual(res.returncode, 0, f"{script} --help failed: {res.stderr}")

    def test_vendored_float32_present_for_ci_guard(self):
        support_dir = ROOT / "src/scaling/support/Data"
        for fn in ("Float32.purs", "Float32.go", "Float32.js", "Float32.rs"):
            self.assertTrue((support_dir / fn).is_file(), f"Missing vendored {fn}")


if __name__ == "__main__":
    unittest.main(verbosity=2)
