#!/usr/bin/env python3
"""Measure Focus on b8x (2,711 modules, 1,287 reachable from Test.Main) end-to-end
compilation for sharpurs (Release & --dev, including `dotnet build`).

Uses read-only `git archive` of pre-octo b8x baseline (`c44cd57c~1`) so the exact
same 2,711-module / 1,287-reachable snapshot is measured apples-to-apples against
purs, iris, mu, purjs, gopurs, phpurs, purust, and pypurs.
"""
from __future__ import annotations

import argparse
from datetime import datetime, timezone
import json
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
HTDOCS = ROOT.parent
SHARPURS_NATIVE = HTDOCS / "sharpurs/sharpurs/bin/sharpurs-native"
B8X_SRC = HTDOCS / "b8x"
B8X_REV = "c44cd57c~1"

TOTAL_RE = re.compile(r"^\[sharpurs\] backend total: (\d+) ms$", re.M)
PHASE_RE = re.compile(r"^\[sharpurs\] ([a-zA-Z0-9 +_#()-]+): (\d+) ms$", re.M)


def clean_build(work: Path) -> None:
    for d in ["output", ".mu-cache"]:
        p = work / d
        if p.exists() or p.is_symlink():
            if p.is_symlink():
                p.unlink()
            else:
                shutil.rmtree(p)
    for f in ["app.dll", "app.runtimeconfig.json", "app.deps.json", "app.pdb", "app"]:
        p = work / f
        if p.exists():
            p.unlink()


def run_sharpurs(
    work: Path,
    dev: bool,
    no_cache: bool = False,
    verbose: bool = True,
    with_link: bool = True,
) -> dict:
    cmd = [str(SHARPURS_NATIVE), "--spago-test", "--main", "Test.Main"]
    if with_link:
        cmd.extend(["-o", "app.dll"])
    if verbose:
        cmd.append("--verbose")
    if dev:
        cmd.append("--dev")
    if no_cache:
        cmd.append("--no-cache")
    t0 = time.perf_counter()
    proc = subprocess.run(cmd, cwd=work, capture_output=True, text=True, timeout=300)
    wall_ms = (time.perf_counter() - t0) * 1000.0
    if proc.returncode != 0:
        raise RuntimeError(
            f"sharpurs failed (dev={dev}, link={with_link}):\n"
            f"{proc.stderr[-2500:]}\n{proc.stdout[-1500:]}"
        )
    raw = proc.stderr + "\n" + proc.stdout
    phases = {k.strip(): int(v) for k, v in PHASE_RE.findall(raw)}
    m_tot = TOTAL_RE.search(raw)
    total_ms = int(m_tot.group(1)) if m_tot else int(round(wall_ms))
    fe_ms = phases.get("mu frontend", phases.get("mu", 0))
    link_ms = phases.get("dotnet link", 0)
    be_ms = max(0, total_ms - fe_ms - link_ms)
    return {
        "wall_ms": round(wall_ms, 2),
        "total_ms": total_ms,
        "fe_ms": fe_ms,
        "be_ms": be_ms,
        "link_ms": link_ms,
        "phases": phases,
    }


def prepare_workspace(work: Path) -> None:
    work.mkdir(parents=True, exist_ok=True)
    archive = subprocess.Popen(
        ["git", "-C", str(B8X_SRC), "archive", B8X_REV],
        stdout=subprocess.PIPE,
    )
    subprocess.run(["tar", "-x", "-C", str(work)], stdin=archive.stdout, check=True)
    assert archive.wait() == 0, f"git archive {B8X_REV} failed"
    for sym in [".spago", "output"]:
        p = work / sym
        if p.exists() or p.is_symlink():
            if p.is_symlink() or p.is_file():
                p.unlink()
            else:
                shutil.rmtree(p)
    b8x_spago = (B8X_SRC / ".spago").resolve()
    assert b8x_spago.is_dir(), f"Missing {b8x_spago}"
    (work / ".spago").symlink_to(b8x_spago)


def measure_mode(work: Path, dev: bool, rounds: int, with_link: bool = True) -> dict:
    main_file = work / "test/Main.purs"
    shared_file = work / "src/Util/Json/String.purs"
    orig_main = main_file.read_text()
    orig_shared = shared_file.read_text()
    assert "Aff crashed: " in orig_main, "Expected literal in b8x test/Main.purs"
    assert "Unexpected string value" in orig_shared, "Expected literal in b8x src/Util/Json/String.purs"

    scenarios = ["cold", "inc_entry_literal", "inc_entry_structural", "inc_shared_utility"]
    runs = {s: [] for s in scenarios}
    noop_runs = []
    mode_label = "dev" if dev else "rel"

    for r in range(rounds + 1):
        main_file.write_text(orig_main)
        shared_file.write_text(orig_shared)
        clean_build(work)

        cold = run_sharpurs(work, dev=dev, with_link=with_link)

        main_file.write_text(orig_main.replace("Aff crashed: ", f"Aff crashed ({r}): ", 1))
        inc_lit = run_sharpurs(work, dev=dev, with_link=with_link)

        main_file.write_text(orig_main + f"\nbenchMarker{r} :: Int\nbenchMarker{r} = {r}\n")
        inc_struct = run_sharpurs(work, dev=dev, with_link=with_link)

        shared_file.write_text(
            orig_shared.replace("Unexpected string value", f"Unexpected string value ({r})", 1)
        )
        inc_shared = run_sharpurs(work, dev=dev, with_link=with_link)

        noop_ms = []
        if dev:
            run_sharpurs(work, dev=dev, verbose=False, with_link=with_link)
            for _ in range(5):
                noop_ms.append(
                    run_sharpurs(work, dev=dev, verbose=False, with_link=with_link)["wall_ms"]
                )

        main_file.write_text(orig_main)
        shared_file.write_text(orig_shared)

        tag = "warmup" if r == 0 else f"round-{r}"
        noop_str = f" | noop={statistics.median(noop_ms):.1f}ms" if noop_ms else ""
        print(
            f"[b8x sharpurs {mode_label} {tag}] "
            f"cold={cold['wall_ms']/1000:.2f}s (fe={cold['fe_ms']/1000:.2f}s be={cold['be_ms']/1000:.2f}s dotnet={cold['link_ms']/1000:.2f}s) | "
            f"lit={inc_lit['wall_ms']/1000:.2f}s ({inc_lit['fe_ms']}ms+{inc_lit['be_ms']}ms+{inc_lit['link_ms']}ms) | "
            f"struct={inc_struct['wall_ms']/1000:.2f}s ({inc_struct['fe_ms']}ms+{inc_struct['be_ms']}ms+{inc_struct['link_ms']}ms) | "
            f"shared={inc_shared['wall_ms']/1000:.2f}s ({inc_shared['fe_ms']}ms+{inc_shared['be_ms']}ms+{inc_shared['link_ms']}ms)"
            f"{noop_str}",
            flush=True,
        )
        if r > 0:
            runs["cold"].append(cold)
            runs["inc_entry_literal"].append(inc_lit)
            runs["inc_entry_structural"].append(inc_struct)
            runs["inc_shared_utility"].append(inc_shared)
            if noop_ms:
                noop_runs.append(round(statistics.median(noop_ms), 2))

    summary = {}
    for s in scenarios:
        summary[s] = {
            "wall_s": round(statistics.median(x["wall_ms"] for x in runs[s]) / 1000.0, 3),
            "total_s": round(statistics.median(x["total_ms"] for x in runs[s]) / 1000.0, 3),
            "fe_s": round(statistics.median(x["fe_ms"] for x in runs[s]) / 1000.0, 3),
            "be_s": round(statistics.median(x["be_ms"] for x in runs[s]) / 1000.0, 3),
            "link_s": round(statistics.median(x["link_ms"] for x in runs[s]) / 1000.0, 3),
            "runs": runs[s],
        }
    if noop_runs:
        summary["noop_ms"] = round(statistics.median(noop_runs), 2)
        summary["noop_rounds_ms"] = noop_runs
    return summary


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--rounds", type=int, default=3)
    parser.add_argument("--modes", default="release,dev", help="Comma-separated: release, dev")
    parser.add_argument("--no-link", action="store_true", help="Emit C# only without dotnet build")
    parser.add_argument(
        "--output",
        type=Path,
        default=ROOT / "var/benchmark/sharpurs-b8x-compile-final.json",
    )
    args = parser.parse_args()
    modes = [m.strip() for m in args.modes.split(",") if m.strip()]

    archive = {
        "created_at_utc": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "rounds": args.rounds,
        "with_link": not args.no_link,
        "b8x_rev": B8X_REV,
        "sharpurs_version": subprocess.check_output([str(SHARPURS_NATIVE), "--version"], text=True).strip(),
    }
    with tempfile.TemporaryDirectory(prefix="polypurs-b8x-sharpurs-") as tmp:
        work = Path(tmp) / "b8x"
        prepare_workspace(work)
        if "release" in modes:
            archive["release"] = measure_mode(work, dev=False, rounds=args.rounds, with_link=not args.no_link)
        if "dev" in modes:
            archive["dev"] = measure_mode(work, dev=True, rounds=args.rounds, with_link=not args.no_link)

    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(json.dumps(archive, indent=2) + "\n")
    print(f"Wrote {args.output}", flush=True)


if __name__ == "__main__":
    main()
