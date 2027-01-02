#!/usr/bin/env python3
"""Build, validate, and measure the 3 Ruby diagnostic benchmarks (pure, ffi, fficc).

Suites:
  - ArrayIndexing: boxed 16384-element array, 8,388,608 accesses, 10 batches, 3 processes (seeds 5, 13, 29)
  - JsonDecoding: 17-case corpus (5 timed), combined phase min of 5 passes after 2 warmups, 3 processes
  - JsonTypedAst: 12-module fixture12 corpus, combined phase min of 5 passes after 2 warmups, 3 processes
"""
import argparse
import gzip
import json
import os
from pathlib import Path
import shutil
import statistics
import subprocess
import sys

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
HTDOCS = ROOT.parent
PURUBY_NATIVE = HTDOCS / "puruby/puruby/bin/puruby-native"
PURUBY_JS = HTDOCS / "puruby/puruby/bin/puruby.js"
PBO_PURUBY = (
    HTDOCS / "purescript-backend-optimizer-puruby"
    if (HTDOCS / "purescript-backend-optimizer-puruby").is_dir()
    else HTDOCS / "purescript-backend-optimizer"
)

DECODING_EXPECTED_SUCCESS = {
    "empty-arrays",
    "flat-record-arrays",
    "nested-records-and-variants",
    "null-and-missing-optionals",
    "unicode-escaping-and-numbers",
    "optional-fields-missing",
    "optional-fields-null",
}


def detect_ruby(preferred=None):
    candidates = []
    if preferred:
        candidates.append(preferred)
    env_rb = os.environ.get("PURUBY_RUBY")
    if env_rb:
        candidates.append(env_rb)
    candidates.extend(["/opt/homebrew/opt/ruby/bin/ruby", "/usr/local/opt/ruby/bin/ruby", "ruby"])
    for exe in candidates:
        if os.path.isfile(exe) and os.access(exe, os.X_OK):
            return exe
        found = shutil.which(exe)
        if found:
            return found
    raise RuntimeError("Ruby 3.3+ interpreter not found")


def puruby_cmd():
    if os.environ.get("PURUBY_JS") != "1" and PURUBY_NATIVE.is_file() and os.access(PURUBY_NATIVE, os.X_OK):
        return [str(PURUBY_NATIVE)]
    return ["node", "--stack-size=4096", str(PURUBY_JS)]


def puruby_packages():
    pkgs = {}
    for directory in sorted((HTDOCS / "puruby").glob("puruby-*")):
        cfg = directory / "spago.yaml"
        if not cfg.is_file():
            continue
        for line in cfg.read_text().splitlines():
            s = line.strip()
            if s.startswith("name:"):
                name = s.split(":", 1)[1].strip().strip('"').strip("'")
                if name and name != "starter":
                    pkgs[name] = directory
                break
    return pkgs


def array_indexing_oracle(size, accesses, seed):
    source = [(i * 17 + seed * 31) % 251 + 1 for i in range(size)]
    start = seed % size
    return sum(source) * (accesses // size) + sum(
        source[(start + i) % size] for i in range(accesses % size)
    )


def build_array_indexing_pure(work, env):
    if work.exists():
        shutil.rmtree(work)
    (work / "src/Test/ArrayIndexing").mkdir(parents=True)
    shutil.copy2(
        ROOT / "src/core/Test/ArrayIndexing/ArrayIndexing.purs",
        work / "src/Test/ArrayIndexing/ArrayIndexing.purs",
    )
    (work / "src/ArrayIndexingMain.purs").write_text(
        """module ArrayIndexingMain (main) where
import Prelude (pure)
import Effect (Effect)
import Test.ArrayIndexing (BoxedArray, nativeReads, boxedReads)
main :: Effect
  { nativeReads :: Array Int -> Int -> Int -> Int -> Int
  , boxedReads :: BoxedArray -> Int -> Int -> Int -> Int
  }
main = pure { nativeReads, boxedReads }
"""
    )
    pkgs = puruby_packages()
    config = (
        "package:\n"
        "  name: rb-array-indexing-diagnostic\n"
        "  dependencies:\n"
        "    - arrays\n"
        "    - effect\n"
        "    - partial\n"
        "    - prelude\n"
        "    - unsafe-coerce\n"
        "workspace:\n"
        "  packageSet:\n"
        "    registry: 77.10.1\n"
        "  extraPackages:\n"
    )
    for name, path in sorted(pkgs.items()):
        config += f"    {name}:\n      path: {json.dumps(str(path))}\n"
    (work / "spago.yaml").write_text(config)
    cached_spago = ROOT / "run/bak/puruby/.spago"
    if cached_spago.is_dir():
        shutil.copytree(cached_spago, work / ".spago", symlinks=False)
    subprocess.run(["spago", "fetch"], cwd=work, env=env, check=True)
    subprocess.run(
        puruby_cmd() + ["--spago", "--main", "ArrayIndexingMain"],
        cwd=work,
        env=env,
        check=True,
    )
    shutil.copy2(ROOT / "bin/benchmark/array-indexing/driver.rb", work / "driver.rb")


def run_array_indexing(work, modes, accesses, batches, env, rb_exe, processes=3, run_only=False):
    out = {}
    default_seeds = [5, 13, 29]
    seeds = (
        default_seeds + [47 + 2 * i for i in range(max(0, processes - len(default_seeds)))]
    )[:processes]
    if "pure" in modes:
        pure_dir = work / "ArrayIndexing-pure"
        if run_only:
            if not (pure_dir / "driver.rb").is_file():
                raise FileNotFoundError(f"Missing frozen build: {pure_dir}")
        else:
            build_array_indexing_pure(pure_dir, env)
        proc_runs = []
        minima_boxed_16384 = []
        for seed in seeds:
            cmd = [rb_exe, "--yjit", str(pure_dir / "driver.rb"), str(accesses), str(batches), str(seed)]
            raw = subprocess.check_output(cmd, cwd=pure_dir, env=env, text=True)
            rows = [json.loads(line) for line in raw.splitlines() if line.strip()]
            assert len(rows) == 6
            for row in rows:
                assert row["checksum"] == array_indexing_oracle(row["size"], accesses, seed)
                assert len(row["ns_per_access"]) == batches
                if row["representation"] == "boxed" and row["size"] == 16384:
                    minima_boxed_16384.append(min(row["ns_per_access"]))
            proc_runs.append({"seed": seed, "rows": rows})
        ns = statistics.median(minima_boxed_16384)
        out["puruby-pure"] = {
            "ns_per_access": ns,
            "boxed_16384_us": ns * accesses / 1000.0,
            "process_minima_ns": minima_boxed_16384,
            "process_runs": proc_runs,
        }
    for mode in ["ffi", "fficc"]:
        if mode not in modes:
            continue
        proc_runs = []
        minima_16384 = []
        for seed in seeds:
            cmd = [
                rb_exe,
                "--yjit",
                str(ROOT / "bin/benchmark/array-indexing/driver_ffi.rb"),
                mode,
                str(accesses),
                str(batches),
                str(seed),
            ]
            raw = subprocess.check_output(cmd, cwd=ROOT, env=env, text=True)
            rows = [json.loads(line) for line in raw.splitlines() if line.strip()]
            assert len(rows) == 3
            for row in rows:
                assert row["checksum"] == array_indexing_oracle(row["size"], accesses, seed)
                assert len(row["ns_per_access"]) == batches
                if row["size"] == 16384:
                    minima_16384.append(min(row["ns_per_access"]))
            proc_runs.append({"seed": seed, "rows": rows})
        ns = statistics.median(minima_16384)
        out["puruby-" + mode] = {
            "ns_per_access": ns,
            "boxed_16384_us": ns * accesses / 1000.0,
            "process_minima_ns": minima_16384,
            "process_runs": proc_runs,
        }
    return out


def build_json_pure(work, suite, env):
    if work.exists():
        shutil.rmtree(work)
    (work / "src/Test" / suite).mkdir(parents=True)
    shutil.copy2(ROOT / f"src/core/Test/{suite}/{suite}.purs", work / f"src/Test/{suite}/{suite}.purs")
    shutil.copy2(ROOT / f"src/core/Test/{suite}/{suite}.rb", work / f"src/Test/{suite}/{suite}.rb")
    entry = f"Test.{suite}"
    if suite == "JsonTypedAst":
        (work / "src/JsonTypedAstEntry.purs").write_text(
            """module JsonTypedAstEntry (main) where
import Prelude
import Effect (Effect)
import PureScript.Backend.Optimizer.CoreFn.TypeTable (decodeTypeTablePS) as TT
import Test.JsonTypedAst (main) as Suite

keepTypeTable = TT.decodeTypeTablePS

main :: Effect Unit
main = Suite.main
"""
        )
        entry = "JsonTypedAstEntry"
    deps = [
        "argonaut-core",
        "argonaut-codecs",
        "arrays",
        "effect",
        "either",
        "integers",
        "maybe",
        "ordered-collections",
        "partial",
        "prelude",
        "strings",
        "tuples",
    ]
    if suite == "JsonTypedAst":
        deps.append("backend-optimizer")
    pkgs = puruby_packages()
    if suite == "JsonTypedAst":
        pkgs["backend-optimizer"] = PBO_PURUBY
        pkgs["purlog"] = HTDOCS / "purlog"
    config = "package:\n  name: rb-json-diagnostic\n  dependencies:\n"
    for dep in sorted(deps):
        config += f"    - {dep}\n"
    config += "workspace:\n  packageSet:\n    registry: 77.10.1\n  extraPackages:\n"
    for name, path in sorted(pkgs.items()):
        config += f"    {name}:\n      path: {json.dumps(str(path))}\n"
    (work / "spago.yaml").write_text(config)
    cached_spago = ROOT / "run/bak/puruby/.spago"
    if cached_spago.is_dir():
        shutil.copytree(cached_spago, work / ".spago", symlinks=False)
    subprocess.run(["spago", "fetch"], cwd=work, env=env, check=True)
    subprocess.run(
        puruby_cmd() + ["--spago", "--main", entry],
        cwd=work,
        env=env,
        check=True,
    )
    return work / "output" / entry / "main.rb"


def validate_json_result(suite, mode, res, oracle):
    assert res["modules"] == oracle["modules"], f"{suite}/{mode}: modules mismatch"
    assert res["json_fingerprints"] == oracle["json_fingerprints"], f"{suite}/{mode}: json_fingerprints mismatch"
    if suite == "JsonTypedAst":
        assert res["fingerprints"] == oracle["fingerprints"], f"{suite}/{mode}: fingerprints mismatch"
    else:
        assert res["names"] == oracle["names"] and res["timed_cases"] == oracle["timed_cases"]
        if mode == "pure":
            assert res["fingerprints"] == oracle["fingerprints"], f"{suite}/pure: fingerprints mismatch"
        else:
            for name, got, want in zip(res["names"], res["fingerprints"], oracle["fingerprints"]):
                if name in DECODING_EXPECTED_SUCCESS:
                    assert got == want, f"{suite}/{mode}: {name} mismatch"
                else:
                    assert got == "", f"{suite}/{mode}: {name} accepted malformed input"


def run_json_suite(work, suite, modes, processes, env, rb_exe, run_only=False):
    if suite == "JsonDecoding":
        corpus_path = ROOT / "test/fixtures/json-decoding/corpus.json"
        oracle = json.loads((ROOT / "test/fixtures/json-decoding/expected.json").read_text())
        ffi_script = ROOT / "bin/benchmark/json-diagnostic/rb_dec.rb"
    else:
        work.mkdir(parents=True, exist_ok=True)
        corpus_path = work / "tast-corpus.json"
        if not (run_only and corpus_path.is_file()):
            corpus_path.write_bytes(
                gzip.decompress((ROOT / "test/fixtures/json-typed-ast/tast-corpus.json.gz").read_bytes())
            )
        oracle = json.loads((ROOT / "test/fixtures/json-typed-ast/expected.json").read_text())
        ffi_script = ROOT / "bin/benchmark/json-diagnostic/rb_tast.rb"

    run_env = dict(env, DIAG_CORPUS=str(corpus_path))
    out = {}
    if "pure" in modes:
        entry_name = "JsonTypedAstEntry" if suite == "JsonTypedAst" else f"Test.{suite}"
        pure_dir = work / f"{suite}-pure"
        if run_only:
            entry_rb = pure_dir / "output" / entry_name / "main.rb"
            if not entry_rb.is_file():
                raise FileNotFoundError(f"Missing frozen build: {entry_rb}")
        else:
            entry_rb = build_json_pure(pure_dir, suite, env)
        runs = []
        for _ in range(processes):
            raw = subprocess.check_output(
                [rb_exe, "--yjit", str(entry_rb)],
                cwd=pure_dir,
                env=run_env,
                text=True,
            )
            res = json.loads(raw)
            validate_json_result(suite, "pure", res, oracle)
            runs.append(res)
        out["puruby-pure"] = {
            "parse_us": statistics.median(r["phases"]["parse"]["time_us"] for r in runs),
            "decode_us": statistics.median(r["phases"]["decode"]["time_us"] for r in runs),
            "combined_us": statistics.median(r["phases"]["combined"]["time_us"] for r in runs),
            "process_runs": runs,
        }
    for mode in ["ffi", "fficc"]:
        if mode not in modes:
            continue
        runs = []
        for _ in range(processes):
            raw = subprocess.check_output(
                [rb_exe, "--yjit", str(ffi_script), mode],
                cwd=ROOT,
                env=run_env,
                text=True,
            )
            res = json.loads(raw)
            validate_json_result(suite, mode, res, oracle)
            runs.append(res)
        out["puruby-" + mode] = {
            "parse_us": statistics.median(r["phases"]["parse"]["time_us"] for r in runs),
            "decode_us": statistics.median(r["phases"]["decode"]["time_us"] for r in runs),
            "combined_us": statistics.median(r["phases"]["combined"]["time_us"] for r in runs),
            "process_runs": runs,
        }
    return out


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--suite", choices=["ArrayIndexing", "JsonDecoding", "JsonTypedAst", "all"], default="all")
    parser.add_argument("--mode", choices=["pure", "ffi", "fficc", "all"], default="all")
    parser.add_argument("--processes", type=int, default=3)
    parser.add_argument("--accesses", type=int, default=1 << 23)
    parser.add_argument("--batches", type=int, default=10)
    parser.add_argument("--ruby", help="Ruby interpreter override")
    parser.add_argument("--work", type=Path, default=ROOT / "run/bak/puruby/diagnostics-work")
    parser.add_argument("--output", type=Path)
    parser.add_argument("--run-only", action="store_true")
    args = parser.parse_args()

    suites = ["ArrayIndexing", "JsonDecoding", "JsonTypedAst"] if args.suite == "all" else [args.suite]
    modes = ["pure", "ffi", "fficc"] if args.mode == "all" else [args.mode]
    rb_exe = detect_ruby(args.ruby)
    env = dict(os.environ)
    spago_paths = [
        str(p)
        for p in (HTDOCS / "puruby/puruby/node_modules/.bin", ROOT / "run/bak/js/node_modules/.bin")
        if p.is_dir()
    ]
    if spago_paths:
        env["PATH"] = env.get("PATH", "") + os.pathsep + os.pathsep.join(spago_paths)

    work = args.work.resolve()
    work.mkdir(parents=True, exist_ok=True)
    results = {}
    for suite in suites:
        print(f"=== {suite} ({','.join(modes)}, processes={args.processes}) ===", flush=True)
        if suite == "ArrayIndexing":
            res = run_array_indexing(work, modes, args.accesses, args.batches, env, rb_exe, args.processes, args.run_only)
            for k, v in res.items():
                print(f"  {k}: {v['boxed_16384_us']:.2f} us ({v['ns_per_access']:.2f} ns/access)", flush=True)
        else:
            res = run_json_suite(work, suite, modes, args.processes, env, rb_exe, args.run_only)
            for k, v in res.items():
                print(
                    f"  {k}: parse={v['parse_us']:.2f} us decode={v['decode_us']:.2f} us combined={v['combined_us']:.2f} us",
                    flush=True,
                )
        results[suite] = res

    if args.output:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(json.dumps(results, indent=2) + "\n")
        print(f"Wrote {args.output}", flush=True)


if __name__ == "__main__":
    main()
