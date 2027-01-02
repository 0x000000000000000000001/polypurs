#!/usr/bin/env python3
"""Build one puruby benchmark mode and measure three validated processes via measure.py."""
import argparse
import hashlib
import json
import math
import subprocess
import sys
from datetime import datetime, timezone
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]


def digest(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def stamp():
    return datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ")


def collect_payload(build_dir):
    payload = {}
    out_dir = build_dir / "output"
    for p in sorted(out_dir.rglob("*")):
        if p.is_file() and p.suffix == ".rb" and ".puruby-cache" not in p.parts:
            payload[str(p)] = digest(p)
    return payload


def toolchain(rb_exe):
    puruby_root = ROOT.parent / "puruby/puruby"
    native_bin = puruby_root / "bin/puruby-native"
    js_bin = puruby_root / "bin/puruby.js"
    active = native_bin if native_bin.is_file() else js_bin

    def git(*args):
        r = subprocess.run(["git", "-C", str(puruby_root), *args], capture_output=True, text=True)
        return r.stdout.strip() if r.returncode == 0 else ""

    ver = subprocess.run([str(active), "--version"], capture_output=True, text=True).stdout.strip()
    rb_ver = subprocess.run([rb_exe, "--yjit", "--version"], capture_output=True, text=True).stdout.strip()
    return {
        "puruby_bin": active.name,
        "puruby_bin_sha256": digest(active),
        "puruby_version": ver,
        "puruby_head": git("rev-parse", "HEAD"),
        "puruby_dirty": bool(git("status", "--porcelain")),
        "ruby_version": rb_ver,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--mode", choices=["pure", "ffi", "fficc", "x"], default="pure")
    parser.add_argument("--wip-included", action="store_true")
    parser.add_argument("--bundle", action="store_true")
    parser.add_argument("--ruby", help="Ruby interpreter override")
    parser.add_argument("--campaign-dir", type=Path)
    args = parser.parse_args()

    key = (
        f"puruby-{args.mode}"
        if args.mode == "x"
        else f"puruby-{args.mode}-{'wip' if args.wip_included else 'stable'}"
    )
    campaign_dir = (args.campaign_dir or ROOT / "var/benchmark" / f"{key}-{stamp()}").resolve()
    if campaign_dir.exists():
        raise ValueError(f"Campaign directory already exists: {campaign_dir}")

    build_cmd = [sys.executable, "-B", str(ROOT / "bin/puruby/driver.py"), "--build-only"]
    run_flags = ["--run-only"]
    if args.mode == "x":
        build_cmd.append("--x")
        run_flags.append("--x")
        sel_key = ""
    else:
        if args.mode in {"ffi", "fficc"}:
            build_cmd.append(f"--{args.mode}")
            run_flags.append(f"--{args.mode}")
        sel = "--wip-included" if args.wip_included else "--stable"
        build_cmd.append(sel)
        run_flags.append(sel)
        sel_key = "wip-included" if args.wip_included else "stable"
    if args.bundle:
        build_cmd.append("--bundle")
        run_flags.append("--bundle")
    if args.ruby:
        build_cmd.extend(["--ruby", args.ruby])
        run_flags.extend(["--ruby", args.ruby])

    subprocess.run(build_cmd, check=True)
    ptr_key = "-".join(filter(None, [
        args.mode,
        sel_key,
        "release",
        "bundle" if args.bundle else "modular",
    ]))
    pointer = ROOT / "tmp/bench-puruby" / f"latest-{ptr_key}.json"
    build_dir = Path(json.loads(pointer.read_text())["artifact"]).resolve()
    manifest = build_dir / "manifest.json"
    rb_exe = json.loads(manifest.read_text())["ruby"]

    plan_entry = {
        "key": key,
        "mode": args.mode,
        "runtime": "puruby",
        "include_wip": bool(args.wip_included),
        "command": [str(ROOT / "bin/puruby/run"), *run_flags, "--artifact", str(build_dir)],
        "cwd": str(ROOT),
        "artifact": str(build_dir),
        "manifest": str(manifest),
        "manifest_sha256": digest(manifest),
        "payload_sha256": collect_payload(build_dir),
    }
    campaign_dir.parent.mkdir(parents=True, exist_ok=True)
    plan_path = campaign_dir.with_suffix(".plan.json")
    plan_path.write_text(json.dumps([plan_entry], indent=2) + "\n")
    subprocess.run(
        [
            sys.executable,
            "-B",
            str(ROOT / "bin/benchmark/measure.py"),
            "--plan",
            str(plan_path),
            "--output",
            str(campaign_dir),
        ],
        check=True,
    )
    (campaign_dir / "toolchain.json").write_text(json.dumps(toolchain(rb_exe), indent=2) + "\n")
    result = json.loads((campaign_dir / "results.json").read_text())[key]
    total = sum(result["times_us"]) / 1000.0
    assert math.isclose(total, result["total_ms"], rel_tol=1e-12, abs_tol=1e-12)
    assert len(result.get("process_runs", [])) == 3
    print(f"\n[{key}] 3-process validated total ({len(result['times_us'])} cases): {total:.3f} ms", flush=True)
    print(f"Results: {campaign_dir / 'results.json'}", flush=True)


if __name__ == "__main__":
    main()
