#!/usr/bin/env python3
"""Stage a gitignored per-backend Spago workspace under build/<backend>."""

import json
import os
from pathlib import Path
import sys


def main():
    if len(sys.argv) != 2 or sys.argv[1] not in ("gopurs", "purust", "phpurs", "pypurs"):
        print(f"Usage: {sys.argv[0]} <gopurs|purust|phpurs|pypurs>", file=sys.stderr)
        sys.exit(2)

    backend = sys.argv[1]
    repo = Path(__file__).resolve().parents[1]
    htdocs = Path(os.environ.get("HTDOCS_ROOT", "/Users/0x1/Documents/htdocs"))
    backend_root = htdocs / backend

    lock = json.loads((repo / "spago.lock").read_text(encoding="utf-8"))
    pkgs = sorted(lock["packages"].keys())

    # Always include transitive overrides that exist in backend_root
    overrides = []
    for p in pkgs:
        cand = backend_root / f"{backend}-{p}"
        if cand.is_dir():
            overrides.append((p, cand))

    # Also check extra transitive deps of backend-specific packages (e.g. avar, free, now, record, random)
    for extra in ("avar", "free", "now", "record", "random", "math"):
        cand = backend_root / f"{backend}-{extra}"
        if cand.is_dir() and all(k != extra for k, _ in overrides):
            overrides.append((extra, cand))

    stage = repo / "build" / backend
    stage.mkdir(parents=True, exist_ok=True)

    for link_name in ("src", "test"):
        dst = stage / link_name
        src = repo / link_name
        if dst.is_symlink() or dst.exists():
            dst.unlink()
        dst.symlink_to(src)

    base_yaml = (repo / "spago.yaml").read_text(encoding="utf-8")
    extra_lines = ["  extraPackages:"]
    for name, path in sorted(overrides):
        extra_lines.append(f"    {name}:")
        extra_lines.append(f"      path: \"{path}\"")

    full_yaml = base_yaml.rstrip() + "\n" + "\n".join(extra_lines) + "\n"
    yaml_path = stage / "spago.yaml"
    old = yaml_path.read_text(encoding="utf-8") if yaml_path.exists() else None
    if old != full_yaml:
        yaml_path.write_text(full_yaml, encoding="utf-8")
        lock_file = stage / "spago.lock"
        if lock_file.exists():
            lock_file.unlink()

    print(f"Staged {stage} with {len(overrides)} {backend} FFI package overrides")


if __name__ == "__main__":
    main()
