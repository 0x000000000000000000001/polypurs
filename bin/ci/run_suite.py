#!/usr/bin/env python3
"""Unified, sharded, README-driven CI benchmark & rewrite runner for all backends.

Consumes `readme_manifest.py` (single source of truth parsed from polypurs/README.md),
`calibrator.py` (universal ~50ms CPU+memory runner probe, shared thresholds, and
conditional Pass-2 paired ABBA escalation), and `oracles.json` (deterministic output
parity digests, checksums, SHA-256, and HTML5/diagnostic verification).

Works uniformly for: purust, gopurs, purjs, phpurs, pypurs, javapurs, sharpurs.
Zero hardcoded paths to htdocs/ or external repos: resolves PureScript Registry
packages via a shared cached `.spago/p` and overlays backend FFI packages from
`--lib-root <dir>`.
"""

import argparse
import glob
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(HERE))
sys.path.insert(0, str(ROOT / "bin/benchmark"))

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

ORACLES_PATH = HERE / "oracles.json"

BACKEND_EXT = {
    "purust": ".rs",
    "gopurs": ".go",
    "purjs": ".js",
    "phpurs": ".php",
    "pypurs": ".py",
    "puruby": ".rb",
    "javapurs": ".java",
    "sharpurs": ".cs",
}

BACKEND_ALT_EXTS = {
    "sharpurs": (".fs",),
}

# Full superset of PureScript Registry 77.10.1 packages required across Core,
# Core-extra (JsonDecoding/JsonTypedAst), Extended, Scaling, and all 22 Rewrites.
REGISTRY_DEPS = [
    "aff",
    "argonaut",
    "argonaut-codecs",
    "argonaut-core",
    "argonaut-traversals",
    "arrays",
    "avar",
    "bifunctors",
    "catenable-lists",
    "console",
    "const",
    "contravariant",
    "control",
    "datetime",
    "distributive",
    "effect",
    "either",
    "enums",
    "exceptions",
    "exists",
    "foldable-traversable",
    "foreign-object",
    "free",
    "functions",
    "functors",
    "gen",
    "identity",
    "integers",
    "invariant",
    "lazy",
    "lists",
    "maybe",
    "newtype",
    "node-buffer",
    "node-fs",
    "node-process",
    "nonempty",
    "now",
    "nullable",
    "numbers",
    "ordered-collections",
    "orders",
    "parallel",
    "partial",
    "prelude",
    "profunctor",
    "record",
    "refs",
    "safe-coerce",
    "st",
    "strings",
    "tailrec",
    "transformers",
    "tuples",
    "type-equality",
    "typelevel-prelude",
    "unfoldable",
    "unsafe-coerce",
    "uuid",
    "variant",
]

# Official Bend 2 small-scale checksums (16/16) from bin/benchmark/scaling-bend2-16/run.py
BEND2_16_SMALL_EXPECTED = {
    "bfs/small": "14600210",
    "editdist/small": "2065873279",
    "gameoflife/small": "2601177279",
    "hashmap/small": "2131256960",
    "kmeans/small": "4021637735",
    "lexer/small": "575312375",
    "mandelbrot/small": "887240761",
    "merkle/small": "524568222",
    "nbody/small": "53437610",
    "queens/small": "3689922158",
    "raytrace/small": "38950",
    "symreg/small": "1329786389",
    "terrain/small": "996862201",
    "tree-bitonic/small": "2456042130",
    "tree-matmul/small": "4292995302",
    "tree-radix/small": "708564684",
}

BEND2_3TIER_EXPECTED = {
    "gameoflife/small": "2601177279",
    "gameoflife/mid": "2236024620",
    "mandelbrot/small": "887240761",
    "mandelbrot/mid": "1375298936",
    "merkle/small": "524568222",
    "merkle/mid": "22253269",
}


def sha256_text(text):
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def strip_timing(text, tdir=None):
    s = text.replace(str(ROOT.resolve()), "<POLYPURS>").replace(str(ROOT), "<POLYPURS>")
    if tdir is not None:
        td = Path(tdir)
        s = s.replace(str(td.resolve()), "<TMP>").replace(str(td), "<TMP>")
    s = re.sub(r"\s*(?:total_ms|loop_total_ms|loop_ms|per_iter_ms|wall_ms)=[0-9.]+", "", s)
    s = re.sub(r"\s*fold=[0-9]+us", "", s)
    s = re.sub(r"\s*build=[0-9]+us", "", s)
    return "\n".join(line.rstrip() for line in s.strip().splitlines())


def run_cmd(cmd, cwd=None, env=None, timeout=600, check=True):
    t0 = time.perf_counter()
    res = subprocess.run(
        list(map(str, cmd)),
        cwd=str(cwd) if cwd else None,
        env=env,
        capture_output=True,
        text=True,
        timeout=timeout,
    )
    elapsed_ms = (time.perf_counter() - t0) * 1000.0
    if check and res.returncode != 0:
        raise RuntimeError(
            f"Command failed (rc={res.returncode}, {elapsed_ms/1000.0:.2f}s): {' '.join(map(str, cmd))}\n"
            f"--- stdout ---\n{(res.stdout or '')[-2000:]}\n"
            f"--- stderr ---\n{(res.stderr or '')[-2000:]}"
        )
    return elapsed_ms, res.stdout or "", res.stderr or "", res.returncode


def ensure_spago_packages(spago_cache_dir, spago_bin=None):
    """Ensure a shared `.spago/p` directory holds all PureScript Registry packages."""
    cache_root = Path(spago_cache_dir).resolve()
    spago_p = cache_root / ".spago/p"
    if spago_p.is_dir():
        have = {d.name.rsplit("-", 1)[0] for d in spago_p.iterdir() if d.is_dir() and "-" in d.name}
        if all(dep in have for dep in REGISTRY_DEPS):
            return spago_p

    # Fast local reuse if polypurs itself already has a populated .spago/p
    for cand in [ROOT / ".spago/p", ROOT / "run/bak/js/spago/p"]:
        if cand.is_dir():
            have = {d.name.rsplit("-", 1)[0] for d in cand.iterdir() if d.is_dir() and "-" in d.name}
            if all(dep in have for dep in REGISTRY_DEPS):
                return cand

    cache_root.mkdir(parents=True, exist_ok=True)
    deps_yaml = "\n".join(f"    - {d}" for d in REGISTRY_DEPS)
    (cache_root / "spago.yaml").write_text(
        f"package:\n  name: polypurs-ci-cache\n  dependencies:\n{deps_yaml}\n"
        f"workspace:\n  packageSet:\n    registry: 77.10.1\n",
        encoding="utf-8",
    )
    (cache_root / "src").mkdir(exist_ok=True)
    (cache_root / "src/Main.purs").write_text("module Main where\n", encoding="utf-8")

    # Seed from existing partial cache if present
    for cand in [ROOT / ".spago/p", ROOT / "run/bak/js/spago/p"]:
        if cand.is_dir() and not spago_p.exists():
            spago_p.parent.mkdir(parents=True, exist_ok=True)
            shutil.copytree(cand, spago_p, dirs_exist_ok=True)

    spago_exe = spago_bin or shutil.which("spago")
    if not spago_exe:
        raise RuntimeError(
            "Cannot populate PureScript registry cache: `spago` not found on PATH and "
            f"--spago-cache ({cache_root}) is incomplete."
        )
    env = os.environ.copy()
    shim_dir = cache_root / ".purs-shim"
    shim_dir.mkdir(exist_ok=True)
    shim = shim_dir / "purs"
    if not shim.exists():
        shim.write_text("#!/bin/sh\necho 0.15.16\n", encoding="utf-8")
        shim.chmod(0o755)
    env["PATH"] = f"{shim_dir}:{env.get('PATH', '')}"
    run_cmd([spago_exe, "fetch"], cwd=cache_root, env=env, timeout=300)
    if not spago_p.is_dir():
        raise RuntimeError(f"spago fetch completed but {spago_p} does not exist")
    return spago_p


class ModuleIndex:
    """Indexes PureScript modules and backend FFI files with deterministic overlay precedence."""

    def __init__(self, backend, spago_p, lib_root=None, pbo_dir=None):
        self.backend = backend
        self.ext = BACKEND_EXT[backend]
        self.alt_exts = BACKEND_ALT_EXTS.get(backend, ())
        self.all_exts = (self.ext,) + self.alt_exts
        self.modules = {}  # module_name -> Path (.purs)
        self.ffi_by_rel = {}  # "Data/Array.rs" -> Path

        # Layer 1 (lowest precedence): PureScript Registry packages
        for pkg_dir in sorted(Path(spago_p).iterdir()):
            src = pkg_dir / "src"
            if src.is_dir():
                self._index_dir(src, overwrite=False)

        # Layer 2: optional purescript-backend-optimizer (needed by core:json-typed-ast)
        if pbo_dir:
            pbo_src = Path(pbo_dir) / "src"
            if pbo_src.is_dir():
                self._index_dir(pbo_src, overwrite=True)

        # Layer 3: vendored scaling support (Data.Float32)
        support_src = ROOT / "src/scaling/support"
        if support_src.is_dir():
            self._index_dir(support_src, overwrite=True)

        # Layer 4 (highest library precedence): backend FFI library overlays (<lib_root>/<backend>-*/src)
        if lib_root and backend != "purjs":
            lr = Path(lib_root)
            if lr.is_dir():
                for pkg_dir in sorted(lr.glob(f"{backend}-*")):
                    # When explicit --pbo-dir is supplied, do not overwrite it with an older vendored backend-optimizer port.
                    if pbo_dir and pkg_dir.name == f"{backend}-backend-optimizer":
                        continue
                    src = pkg_dir / "src"
                    if src.is_dir():
                        self._index_dir(src, overwrite=True)

    def _index_dir(self, src_root, overwrite=True):
        src_root = Path(src_root)
        for f in sorted(src_root.rglob("*.purs")):
            txt = f.read_text(encoding="utf-8", errors="replace")
            m = re.search(r"(?m)^module\s+([A-Z][\w.]*)\b", txt)
            if m:
                mod = m.group(1)
                if overwrite or mod not in self.modules:
                    self.modules[mod] = f
                # Index sibling FFI in the same directory
                for ext in self.all_exts:
                    sib = f.with_suffix(ext)
                    rel = mod.replace(".", "/") + ext
                    if sib.is_file() and (overwrite or rel not in self.ffi_by_rel):
                        self.ffi_by_rel[rel] = sib
        for ext in self.all_exts:
            for f in sorted(src_root.rglob(f"*{ext}")):
                rel = str(f.relative_to(src_root)).replace("\\", "/")
                if overwrite or rel not in self.ffi_by_rel:
                    self.ffi_by_rel[rel] = f

    def stage_reachable(self, entry_modules, extra_src_dirs, stage_dir):
        """Stage only transitively reachable modules + matching FFI files into `stage_dir`."""
        local_mods = dict(self.modules)
        local_ffi = dict(self.ffi_by_rel)

        for d in extra_src_dirs:
            dp = Path(d)
            if not dp.is_dir():
                continue
            for f in sorted(dp.rglob("*.purs")):
                txt = f.read_text(encoding="utf-8", errors="replace")
                m = re.search(r"(?m)^module\s+([A-Z][\w.]*)\b", txt)
                if m:
                    mod = m.group(1)
                    local_mods[mod] = f
                    for ext in self.all_exts:
                        sib = f.with_suffix(ext)
                        rel = mod.replace(".", "/") + ext
                        if sib.is_file():
                            local_ffi[rel] = sib
            for ext in self.all_exts:
                for f in sorted(dp.rglob(f"*{ext}")):
                    rel = str(f.relative_to(dp)).replace("\\", "/")
                    local_ffi[rel] = f

        selected = {}
        ffi_extra_roots = []
        pending = list(entry_modules)
        while pending:
            mod = pending.pop()
            if mod in selected or mod == "Prim" or mod.startswith("Prim."):
                continue
            if mod not in local_mods:
                raise RuntimeError(f"Missing PureScript module '{mod}' while staging {entry_modules}")
            p = local_mods[mod]
            selected[mod] = p
            txt = p.read_text(encoding="utf-8", errors="replace")
            # Match `import Foo.Bar` lines (ignoring comments)
            for m in re.finditer(r"(?m)^\s*import\s+([A-Z][\w.]*)\b", txt):
                pending.append(m.group(1))
            # Also follow direct sibling FFI cross-module imports (e.g. JS `from "../Mod.Name/index.js"`)
            rel_ffi = mod.replace(".", "/") + self.ext
            ffi_src = p.with_suffix(self.ext)
            if not ffi_src.is_file():
                ffi_src = local_ffi.get(rel_ffi)
            if ffi_src and ffi_src.is_file():
                ftxt = ffi_src.read_text(encoding="utf-8", errors="replace")
                # JS FFI cross-module imports: `from "../Mod.Name/index.js"`
                for fm in re.finditer(r"""from\s+["']\.\./([A-Z][\w.]*)/index\.js["']""", ftxt):
                    fmod = fm.group(1)
                    pending.append(fmod)
                    if fmod not in ffi_extra_roots:
                        ffi_extra_roots.append(fmod)
                # Python FFI cross-module imports: `from . import m_Mod__Name`
                for fm in re.finditer(r"(?m)^\s*from\s+\.\s+import\s+m_([A-Za-z0-9_]+)\b", ftxt):
                    fmod = fm.group(1).replace("__", ".")
                    pending.append(fmod)
                    if fmod not in ffi_extra_roots:
                        ffi_extra_roots.append(fmod)
                # Java standalone FFI cross-module imports/references: `ffi.Mod.Name` (or legacy `NameFfi`)
                if self.backend == "javapurs":
                    for fm in re.finditer(r"\bffi\.((?:[A-Za-z0-9_]+\.)*[A-Za-z0-9_]+)\b", ftxt):
                        raw = fm.group(1)
                        cands = [raw, raw.replace("_", ".")]
                        if raw.endswith("Ffi"):
                            cands += [raw[:-3], raw[:-3].replace("_", ".")]
                        for fmod in cands:
                            if fmod != mod and fmod in local_mods:
                                pending.append(fmod)
                                if fmod not in ffi_extra_roots:
                                    ffi_extra_roots.append(fmod)
                                break
                    pkg_m = re.search(r"(?m)^\s*package\s+ffi(?:\.([A-Za-z0-9_.]+))?\s*;", ftxt)
                    if pkg_m:
                        pkg_prefix = (pkg_m.group(1) + ".") if pkg_m.group(1) else ""
                        for fm in re.finditer(r"\b([A-Z][A-Za-z0-9_]*)Ffi\b", ftxt):
                            cand = pkg_prefix + fm.group(1)
                            if cand != mod and cand in local_mods:
                                pending.append(cand)
                                if cand not in ffi_extra_roots:
                                    ffi_extra_roots.append(cand)

        stage_dir = Path(stage_dir)
        if stage_dir.exists():
            shutil.rmtree(stage_dir)
        stage_dir.mkdir(parents=True)

        for mod, purs_src in sorted(selected.items()):
            rel_purs = mod.replace(".", "/") + ".purs"
            dst_purs = stage_dir / rel_purs
            dst_purs.parent.mkdir(parents=True, exist_ok=True)
            os.symlink(purs_src.resolve(), dst_purs)

            # Stage primary FFI (.cs) if present; only stage alternate FFI (.fs) when primary is absent
            staged_primary = False
            for ext in self.all_exts:
                rel_ffi = mod.replace(".", "/") + ext
                ffi_src = purs_src.with_suffix(ext)
                if not ffi_src.is_file():
                    ffi_src = local_ffi.get(rel_ffi)
                if ffi_src and ffi_src.is_file():
                    dst_ffi = stage_dir / rel_ffi
                    if not dst_ffi.exists():
                        os.symlink(ffi_src.resolve(), dst_ffi)
                    if ext == self.ext:
                        staged_primary = True
                        break
                if staged_primary:
                    break

        return len(selected), ffi_extra_roots


def compiler_cmd_prefix(compiler_path):
    cp = str(compiler_path)
    if cp.endswith(".js") or cp.endswith(".mjs"):
        return ["node", "--stack-size=32768", "--max-old-space-size=8192", cp]
    return [cp]


def dir_size_bytes(path, suffixes=None):
    p = Path(path)
    if p.is_file():
        return p.stat().st_size
    if not p.is_dir():
        return 0
    total = 0
    for f in p.rglob("*"):
        if f.is_file():
            if suffixes is None or f.suffix in suffixes:
                total += f.stat().st_size
    return total


def compile_target(
    backend,
    compiler_path,
    entry_module,
    stage_dir,
    out_dir,
    profile="release",
    shared_build_cache=None,
    extra_roots=None,
    timeout=600,
):
    """Compile staged PureScript sources with the requested backend compiler.

    Returns `(run_cmd_prefix, artifact_bytes, compile_wall_ms)`.
    """
    out_dir = Path(out_dir)
    if out_dir.exists():
        shutil.rmtree(out_dir)
    out_dir.mkdir(parents=True)

    env = os.environ.copy()
    env.setdefault("CARGO_BUILD_JOBS", "2")
    env.setdefault("GOMAXPROCS", "2")
    env.setdefault("RAYON_NUM_THREADS", "2")

    if shared_build_cache:
        cache_p = Path(shared_build_cache)
        cache_p.mkdir(parents=True, exist_ok=True)
        if backend == "purust":
            env["CARGO_TARGET_DIR"] = str(cache_p / "cargo-target")
        elif backend == "gopurs":
            env["GOCACHE"] = str(cache_p / "go-build")

    prof_flag = "--dev" if profile == "dev" else "--release"
    src_glob = str(Path(stage_dir) / "**/*.purs")
    prefix = compiler_cmd_prefix(compiler_path)

    if backend == "purjs":
        cmd = prefix + ["--force", "--no-cache", prof_flag, "--main", entry_module]
        if extra_roots:
            cmd += ["--roots", ",".join([entry_module] + list(extra_roots))]
        cmd += ["--sources", src_glob, "--output", str(out_dir)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        entry_js = out_dir / entry_module / "main.mjs"
        if not entry_js.is_file():
            raise RuntimeError(f"purjs did not emit {entry_js}")
        art_bytes = dir_size_bytes(out_dir, suffixes={".js", ".mjs"})
        return ["node", "--stack-size=16384", str(entry_js)], art_bytes, ms

    if backend == "gopurs":
        bin_path = out_dir / "app-go"
        cmd = prefix + ["--force", prof_flag, "--no-gpu", "--main", entry_module, "--sources", src_glob, "--output", str(out_dir / "go"), "-o", str(bin_path)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        if not bin_path.is_file():
            raise RuntimeError(f"gopurs did not emit {bin_path}")
        art_bytes = dir_size_bytes(out_dir / "go", suffixes={".go"})
        return [str(bin_path)], art_bytes, ms

    if backend == "purust":
        bin_path = out_dir / "app-rs"
        cmd = prefix + ["--force", prof_flag, "--no-gpu", "--no-auto-par", "--main", entry_module, "--sources", src_glob, "--output", str(out_dir / "rs"), "-o", str(bin_path)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        if not bin_path.is_file():
            raise RuntimeError(f"purust did not emit {bin_path}")
        art_bytes = dir_size_bytes(out_dir / "rs", suffixes={".rs"})
        return [str(bin_path)], art_bytes, ms

    if backend == "phpurs":
        cmd = prefix + ["--force", "--no-cache", prof_flag, "--main", entry_module, "--sources", src_glob, "--output", str(out_dir)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        entry_php = out_dir / entry_module / "main.mod.php"
        if not entry_php.is_file():
            entry_php = out_dir / entry_module / "main.php"
        if not entry_php.is_file():
            raise RuntimeError(f"phpurs did not emit main PHP entry under {out_dir / entry_module}")
        art_bytes = dir_size_bytes(out_dir, suffixes={".php"})
        php_cmd = [
            "php",
            "-d", "xdebug.mode=off",
            "-d", "memory_limit=1G",
            "-d", "opcache.enable_cli=1",
            "-d", "opcache.file_update_protection=0",
            "-d", "opcache.jit_buffer_size=128M",
            "-d", "opcache.jit=1253",
            "-d", "opcache.jit_max_root_traces=8192",
            "-d", "opcache.jit_max_exit_counters=32767",
            str(entry_php),
        ]
        return php_cmd, art_bytes, ms

    if backend == "pypurs":
        cmd = prefix + ["--force", "--no-cache", prof_flag, "--main", entry_module, "--sources", src_glob, "--output", str(out_dir)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        entry_py = out_dir / entry_module / "main.py"
        if not entry_py.is_file():
            raise RuntimeError(f"pypurs did not emit {entry_py}")
        art_bytes = dir_size_bytes(out_dir, suffixes={".py"})
        return [sys.executable, "-B", str(entry_py)], art_bytes, ms

    if backend == "puruby":
        cmd = prefix + ["--force", "--no-cache", prof_flag, "--main", entry_module, "--sources", src_glob, "--output", str(out_dir)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        entry_rb = out_dir / entry_module / "main.rb"
        if not entry_rb.is_file():
            raise RuntimeError(f"puruby did not emit {entry_rb}")
        art_bytes = dir_size_bytes(out_dir, suffixes={".rb"})
        rb_bin = os.environ.get("PURUBY_RUBY") or ("/opt/homebrew/opt/ruby/bin/ruby" if os.path.exists("/opt/homebrew/opt/ruby/bin/ruby") else (shutil.which("ruby") or "ruby"))
        return [rb_bin, "--yjit", str(entry_rb)], art_bytes, ms

    if backend == "javapurs":
        jar_path = out_dir / "app.jar"
        cmd = prefix + ["--force", "--no-cache", prof_flag, "--main", entry_module]
        if extra_roots:
            cmd += ["--roots", ",".join([entry_module] + list(extra_roots))]
        cmd += ["--sources", src_glob, "--output", str(out_dir), "-o", str(jar_path)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        if not jar_path.is_file():
            raise RuntimeError(f"javapurs did not emit {jar_path}")
        art_bytes = dir_size_bytes(out_dir / "java", suffixes={".java"})
        java_bin = os.environ.get("JAVA") or shutil.which("java") or "java"
        return [java_bin, "-Xss100M", "-jar", str(jar_path)], art_bytes, ms

    if backend == "sharpurs":
        env["DOTNET_CLI_TELEMETRY_OPTOUT"] = "1"
        env["DOTNET_SKIP_FIRST_TIME_EXPERIENCE"] = "1"
        env["DOTNET_EnableCrashReport"] = "0"
        env["DOTNET_EnableDiagnostics"] = "0"
        cs_out = out_dir / "cs"
        cs_out.mkdir(parents=True, exist_ok=True)
        bin_path = out_dir / "app-cs"
        cmd = prefix + ["--force", "--no-cache", prof_flag, "--main", entry_module, "--sources", src_glob, "--output", str(cs_out), "-o", str(bin_path)]
        ms, _, _, _ = run_cmd(cmd, env=env, timeout=timeout)
        if not bin_path.is_file():
            raise RuntimeError(f"sharpurs did not emit {bin_path}")
        art_bytes = dir_size_bytes(cs_out, suffixes={".cs", ".fs"})
        return [str(bin_path)], art_bytes, ms

    raise ValueError(f"Unsupported backend for compilation: {backend}")


def _write_deterministic_rgba8(path, width=64, height=64):
    """Create a deterministic 64x64 RGBA8 test image for purs-lodepng."""
    buf = bytearray(width * height * 4)
    idx = 0
    for y in range(height):
        for x in range(width):
            buf[idx] = (x * 4 + y) & 255
            buf[idx + 1] = (y * 4 + (x ^ y)) & 255
            buf[idx + 2] = ((x * 3 + y * 5) ^ 0x5A) & 255
            buf[idx + 3] = 255 if ((x + y) & 7) != 0 else 192
            idx += 4
    Path(path).write_bytes(bytes(buf))


def prepare_and_run_target(
    target_spec,
    backend,
    compiler_path,
    mod_index,
    work_root,
    profile="release",
    shared_build_cache=None,
    calibrator=None,
    oracles=None,
    record_oracles=False,
    run_rounds=3,
):
    """Stage, compile, execute, and deterministically verify one README manifest target."""
    tid = target_spec["id"]
    kind = target_spec["kind"]
    safe_id = re.sub(r"[^a-zA-Z0-9_.-]+", "_", tid)
    tdir = Path(work_root) / safe_id / profile
    if tdir.exists():
        shutil.rmtree(tdir)
    tdir.mkdir(parents=True)
    stage_dir = tdir / "staged"
    out_dir = tdir / "out"
    aux_dir = tdir / "aux"
    aux_dir.mkdir()

    extra_src_dirs = []
    entry_module = "Main"
    env_extra = {}

    if kind == "core_app_wip":
        from status_suite import all_cases, generate_suite_module  # noqa: E402
        cases = all_cases()
        (aux_dir / "AppWip.purs").write_text(
            generate_suite_module(cases, module_name="AppWip", mode="pure"),
            encoding="utf-8",
        )
        extra_src_dirs = [ROOT / "src/common", ROOT / "src/core", aux_dir]
        entry_module = "AppWip"

    elif kind == "core_array_indexing":
        (aux_dir / "ArrayIndexingCI.purs").write_text(
            "module ArrayIndexingCI (main) where\n"
            "import Prelude\n"
            "import Data.Array (range)\n"
            "import Effect (Effect)\n"
            "import Effect.Console (log)\n"
            "import Test.ArrayIndexing (BoxedArray, nativeReads, boxedReads)\n"
            "import Unsafe.Coerce (unsafeCoerce)\n"
            "main :: Effect Unit\n"
            "main = do\n"
            "  let arr = map (\\i -> (i * 17 + 3) `mod` 997) (range 0 1023)\n"
            "  let n1 = nativeReads arr 1024 50000 13\n"
            "  let n2 = boxedReads (unsafeCoerce arr :: BoxedArray) 1024 50000 13\n"
            "  log (\"array_indexing=\" <> show n1 <> \":\" <> show n2)\n",
            encoding="utf-8",
        )
        extra_src_dirs = [ROOT / "src/core/Test/ArrayIndexing", aux_dir]
        entry_module = "ArrayIndexingCI"

    elif kind == "core_json_decoding":
        extra_src_dirs = [ROOT / "src/core/Test/JsonDecoding"]
        # Registry argonaut-codecs lacks the decodeJsonStringWith alias provided by
        # gopurs/purust-argonaut-codecs; synthesize a pure shim only when absent.
        parser_src = mod_index.modules.get("Data.Argonaut.Decode.Parser")
        if parser_src and "decodeJsonStringWith" not in parser_src.read_text(encoding="utf-8", errors="replace"):
            shim_dst = aux_dir / "Data/Argonaut/Decode/Parser.purs"
            shim_dst.parent.mkdir(parents=True, exist_ok=True)
            base_txt = parser_src.read_text(encoding="utf-8")
            shim_dst.write_text(
                base_txt
                + "\n\ndecodeJsonStringWith :: forall a. (Json -> Either JsonDecodeError a) -> String -> Either JsonDecodeError a\n"
                + "decodeJsonStringWith decoder text = parseJson text >>= decoder\n",
                encoding="utf-8",
            )
            extra_src_dirs.append(aux_dir)
        entry_module = "Test.JsonDecoding"
        env_extra["DIAG_CORPUS"] = str(ROOT / "test/fixtures/json-decoding/corpus.json")

    elif kind == "core_json_typed_ast":
        extra_src_dirs = [ROOT / "src/core/Test/JsonTypedAst"]
        entry_module = "Test.JsonTypedAst"
        gz_path = ROOT / "test/fixtures/json-typed-ast/tast-corpus.json.gz"
        corpus_out = aux_dir / "tast-corpus.json"
        with gzip.open(gz_path, "rb") as gz_in:
            corpus_out.write_bytes(gz_in.read())
        env_extra["DIAG_CORPUS"] = str(corpus_out)

    elif kind == "extended_suite":
        items = target_spec.get("measured_extended_items") or [
            "File I/O", "STArray Operations", "String Operations", "Aff Operations", "Parallelism"
        ]
        include_par = "Parallelism" in items
        (tdir / "var").mkdir(exist_ok=True)
        par_import = "import Test.Parallelism as Parallelism\n" if include_par else ""
        par_call = (
            "    r5 <- Parallelism.act\n"
            "    liftEffect $ log (\"ext:par=\" <> r5)\n"
            if include_par else ""
        )
        (aux_dir / "ExtendedCI.purs").write_text(
            "module ExtendedCI (main) where\n"
            "import Prelude\n"
            "import Effect (Effect)\n"
            "import Effect.Console (log)\n"
            "import Effect.Class (liftEffect)\n"
            "import Effect.Aff (launchAff_)\n"
            "import Test.FileOps as FileOps\n"
            "import Test.STArray as STArray\n"
            "import Test.StringOps as StringOps\n"
            "import Test.AffOperations as AffOperations\n"
            + par_import +
            "main :: Effect Unit\n"
            "main = do\n"
            "  r1 <- FileOps.act\n"
            "  r2 <- STArray.act\n"
            "  r3 <- StringOps.act\n"
            "  log (\"ext:file=\" <> r1)\n"
            "  log (\"ext:starray=\" <> r2)\n"
            "  log (\"ext:string=\" <> r3)\n"
            "  launchAff_ do\n"
            "    r4 <- AffOperations.act\n"
            "    liftEffect $ log (\"ext:aff=\" <> r4)\n"
            + par_call,
            encoding="utf-8",
        )
        extra_src_dirs = [ROOT / "src/common", ROOT / "src/extended", aux_dir]
        entry_module = "ExtendedCI"

    elif kind == "http_server":
        (aux_dir / "HttpCI.purs").write_text(
            "module HttpCI (main) where\n"
            "import Prelude\n"
            "import Effect (Effect)\n"
            "import Effect.Console (log)\n"
            "import Http (Response, handleRoute)\n"
            "summarize :: Response -> String\n"
            "summarize r =\n"
            "  show r.status <> \"|\" <> r.contentType <> \"|\" <> r.contentLength <> \"|\" <> r.body\n"
            "main :: Effect Unit\n"
            "main = do\n"
            "  log (\"http:root=\" <> summarize (handleRoute \"GET\" \"/\"))\n"
            "  log (\"http:ping=\" <> summarize (handleRoute \"GET\" \"/ping\"))\n"
            "  log (\"http:json=\" <> summarize (handleRoute \"GET\" \"/json\"))\n"
            "  log (\"http:item42=\" <> summarize (handleRoute \"GET\" \"/item/42\"))\n"
            "  log (\"http:compute20000=\" <> summarize (handleRoute \"GET\" \"/compute/20000\"))\n"
            "  log (\"http:echo=\" <> summarize (handleRoute \"GET\" \"/echo/purescript-http-lab\"))\n"
            "  log (\"http:missing=\" <> summarize (handleRoute \"GET\" \"/missing\"))\n"
            "  log (\"http:method=\" <> summarize (handleRoute \"POST\" \"/\"))\n",
            encoding="utf-8",
        )
        extra_src_dirs = [ROOT / "src/http/src", aux_dir]
        entry_module = "HttpCI"

    elif kind == "scaling_bend2_3tier":
        # Open ScalingBend2's export list in staged copy so CI verifies small+mid checksums quickly on CPU runners.
        b2_src = (ROOT / "src/scaling/bend2/ScalingBend2.purs").read_text(encoding="utf-8")
        b2_open = re.sub(r"(?m)^module\s+ScalingBend2\s*\(main\)\s*where", "module ScalingBend2 where", b2_src, count=1)
        (aux_dir / "ScalingBend2.purs").write_text(b2_open, encoding="utf-8")
        (aux_dir / "Scaling3TierCI.purs").write_text(
            "module Scaling3TierCI (main) where\n"
            "import Prelude\n"
            "import Data.Array as Array\n"
            "import Data.Int (toNumber)\n"
            "import Effect (Effect)\n"
            "import Effect.Console (log)\n"
            "import ScalingBend2 (gameOfLife, mandelbrot, merkle, f64Wave, showU32)\n"
            "mkWave :: Int -> Array Number\n"
            "mkWave n = map (\\i -> toNumber (mod i 997) / 997.0) (Array.range 0 (n - 1))\n"
            "main :: Effect Unit\n"
            "main = do\n"
            "  log (\"gameoflife/small|\" <> showU32 (gameOfLife 1 2))\n"
            "  log (\"gameoflife/mid|\" <> showU32 (gameOfLife 11 32))\n"
            "  log (\"mandelbrot/small|\" <> showU32 (mandelbrot 2 7))\n"
            "  log (\"mandelbrot/mid|\" <> showU32 (mandelbrot 11 51))\n"
            "  log (\"merkle/small|\" <> showU32 (merkle 4 13))\n"
            "  log (\"merkle/mid|\" <> showU32 (merkle 12 1337))\n"
            "  log (\"f64-wave/small|\" <> show (f64Wave (mkWave 100)))\n"
            "  log (\"f64-wave/mid|\" <> show (f64Wave (mkWave 10000)))\n",
            encoding="utf-8",
        )
        extra_src_dirs = [ROOT / "src/common", aux_dir]
        entry_module = "Scaling3TierCI"

    elif kind == "scaling_bend2_16":
        extra_src_dirs = [ROOT / "src/common", ROOT / "src/scaling/bend2-16"]
        entry_module = "Scaling.Bend2.Small"

    elif kind == "scaling_sha3":
        extra_src_dirs = [ROOT / "src/common", ROOT / "src/scaling/showcase-sha3"]
        entry_module = "ShowcaseSha3"

    elif kind == "scaling_linalg":
        (aux_dir / "LinAlgCI.purs").write_text(
            "module LinAlgCI (main) where\n"
            "import Prelude\n"
            "import Effect (Effect)\n"
            "import Effect.Console (log)\n"
            "import ShowcaseLinAlg as LA\n"
            "main :: Effect Unit\n"
            "main = do\n"
            "  let vI = LA.mkIntVec 256 1 17\n"
            "  let vI2 = LA.mkIntVec 256 7 31\n"
            "  log (\"dot-int/small|\" <> show (LA.runDotInt vI vI2))\n"
            "  let vD = LA.mkF64Vec 256 1 17\n"
            "  let vD2 = LA.mkF64Vec 256 5 31\n"
            "  log (\"vec-f64/small|\" <> show (LA.runVecF64 vD vD2))\n"
            "  let vF = LA.mkF32Vec 256 1 17\n"
            "  let vF2 = LA.mkF32Vec 256 5 31\n"
            "  log (\"vec-f32/small|\" <> show (LA.runVecF32 vF vF2))\n"
            "  let mI1 = LA.mkMatInt 16 1 17\n"
            "  let mI2 = LA.mkMatInt 16 3 31\n"
            "  log (\"matmul-int/small|\" <> show (LA.runMatMulInt mI1 mI2 16))\n"
            "  let mD1 = LA.mkMatF64 16 1 17\n"
            "  let mD2 = LA.mkMatF64 16 3 31\n"
            "  log (\"matmul-f64/small|\" <> show (LA.runMatMulF64 mD1 mD2 16))\n"
            "  let mF1 = LA.mkMatF32 16 1 17\n"
            "  let mF2 = LA.mkMatF32 16 3 31\n"
            "  log (\"matmul-f32/small|\" <> show (LA.runMatMulF32 mF1 mF2 16))\n",
            encoding="utf-8",
        )
        extra_src_dirs = [ROOT / "src/common", ROOT / "src/scaling/showcase-linalg", aux_dir]
        entry_module = "LinAlgCI"

    elif kind == "rewrite":
        rw_name = target_spec["rewrite"]
        rw_dir = ROOT / "rewrites" / rw_name
        entry_module = target_spec.get("entry", "Main")
        extra_src_dirs = [rw_dir / "src"]
        if rw_name == "purs-cmark":
            extra_src_dirs.append(rw_dir / "test")
        elif rw_name == "purs-prettier":
            (aux_dir / "BenchW4.purs").write_text(
                "module BenchW4 where\n"
                "import Prelude\n"
                "import Data.Either (Either(..))\n"
                "import Effect (Effect)\n"
                "import Effect.Console (log)\n"
                "import Main (genJsonWorkload, genJsWorkload, checksumSummary)\n"
                "import Prettier.Doc (EndOfLine(..), PrintOptions)\n"
                "import Prettier.Js (formatJsWith)\n"
                "import Prettier.Json (formatJsonWith)\n"
                "optsOf :: Int -> PrintOptions\n"
                "optsOf pw = { printWidth: pw, tabWidth: 2, useTabs: false, endOfLine: EolLF }\n"
                "main :: Effect Unit\n"
                "main = do\n"
                "  let jsonSrc = genJsonWorkload 120\n"
                "  let jsSrc = genJsWorkload 30\n"
                "  case formatJsonWith (optsOf 80) jsonSrc of\n"
                "    Left err -> log (\"W1_json_80=ERR:\" <> err)\n"
                "    Right out -> log (\"W1_json_80 \" <> checksumSummary out)\n"
                "  case formatJsonWith (optsOf 40) jsonSrc of\n"
                "    Left err -> log (\"W2_json_40=ERR:\" <> err)\n"
                "    Right out -> log (\"W2_json_40 \" <> checksumSummary out)\n"
                "  case formatJsWith (optsOf 80) jsSrc of\n"
                "    Left err -> log (\"W3_js_80=ERR:\" <> err)\n"
                "    Right out -> log (\"W3_js_80 \" <> checksumSummary out)\n"
                "  case formatJsWith (optsOf 40) jsSrc of\n"
                "    Left err -> log (\"W4_js_40=ERR:\" <> err)\n"
                "    Right out -> log (\"W4_js_40 \" <> checksumSummary out)\n",
                encoding="utf-8",
            )
            extra_src_dirs.append(aux_dir)
            entry_module = "BenchW4"
    else:
        raise ValueError(f"Unsupported target kind: {kind}")

    staged_count, ffi_extra_roots = mod_index.stage_reachable([entry_module], extra_src_dirs, stage_dir)

    # Interleaved compile measurement
    def _do_compile():
        cmd_prefix, art_bytes, c_ms = compile_target(
            backend, compiler_path, entry_module, stage_dir, out_dir,
            profile=profile, shared_build_cache=shared_build_cache,
            extra_roots=ffi_extra_roots,
        )
        return c_ms, (cmd_prefix, art_bytes)

    if calibrator is not None:
        comp_m = calibrator.measure_interleaved(_do_compile, profile="composite", rounds=1, warmup=0)
        run_prefix, artifact_bytes = comp_m["payload"]
        compile_ms = comp_m["raw_median_ms"]
        compile_norm = comp_m["norm_median_ratio"]
    else:
        compile_ms, (run_prefix, artifact_bytes) = _do_compile()
        compile_norm = None

    # Build execution & oracle verification closure
    run_env = os.environ.copy()
    run_env.update(env_extra)
    if backend == "purust":
        run_env["PURUST_NO_GPU"] = "1"
    elif backend == "gopurs":
        run_env["GOPURS_NO_GPU"] = "1"

    def _exec_workload():
        return _run_target_workload(target_spec, run_prefix, tdir, run_env)

    if calibrator is not None:
        warmup_runs = 1 if run_rounds > 1 else 0
        rt_m = calibrator.measure_interleaved(_exec_workload, profile="composite", rounds=run_rounds, warmup=warmup_runs)
        runtime_ms = rt_m["raw_median_ms"]
        runtime_norm = rt_m["norm_median_ratio"]
        oracle_sig = rt_m["payload"]
    else:
        runtime_ms, oracle_sig = _exec_workload()
        runtime_norm = None

    # Verify deterministic oracle
    oracle_ok, oracle_detail = _verify_oracle(target_spec, oracle_sig, oracles, record_oracles)

    return {
        "id": tid,
        "category": target_spec["category"],
        "profile": profile,
        "staged_modules": staged_count,
        "artifact_bytes": artifact_bytes,
        "compile_ms": round(compile_ms, 2),
        "compile_norm": compile_norm,
        "runtime_ms": round(runtime_ms, 3),
        "runtime_norm": runtime_norm,
        "oracle_ok": oracle_ok,
        "oracle_detail": oracle_detail,
        "oracle_sig": oracle_sig,
        "_run_prefix": run_prefix,
        "_tdir": str(tdir),
        "_run_env": run_env,
        "_stage_dir": str(stage_dir),
        "_entry_module": entry_module,
    }


def _run_target_workload(target_spec, run_prefix, tdir, run_env):
    """Execute the deterministic parity workload and return `(elapsed_ms, canonical_signature)`."""
    kind = target_spec["kind"]

    if kind == "core_app_wip":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=300)
        # Validate via polypurs/bin/benchmark/validate.py
        val = subprocess.run(
            [sys.executable, "-B", str(ROOT / "bin/benchmark/validate.py")],
            input=out,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if val.returncode != 0:
            raise RuntimeError(f"AppWip oracle validation failed:\n{val.stderr or val.stdout}")
        return ms, {"kind": "app_wip", "validated": True, "summary": val.stdout.strip().splitlines()[-1] if val.stdout.strip() else "ok"}

    if kind == "core_array_indexing":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=120)
        line = out.strip().splitlines()[-1]
        return ms, {"kind": "exact", "text": line}

    if kind in ("core_json_decoding", "core_json_typed_ast"):
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=180)
        payload = json.loads(out.strip().splitlines()[-1])
        exp_file = (
            ROOT / "test/fixtures/json-decoding/expected.json"
            if kind == "core_json_decoding"
            else ROOT / "test/fixtures/json-typed-ast/expected.json"
        )
        exp = json.loads(exp_file.read_text(encoding="utf-8"))
        if payload.get("fingerprints") != exp.get("fingerprints"):
            raise RuntimeError(f"{target_spec['id']} AST fingerprint mismatch vs {exp_file.name}")
        if payload.get("json_fingerprints") != exp.get("json_fingerprints"):
            raise RuntimeError(f"{target_spec['id']} JSON fingerprint mismatch vs {exp_file.name}")
        return ms, {"kind": "json_expected", "modules": payload.get("modules"), "sha256": sha256_text(json.dumps(payload.get("fingerprints")))}

    if kind == "extended_suite":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=300)
        lines = [l.strip() for l in out.strip().splitlines() if l.strip().startswith("ext:")]
        kv = dict(l.split("=", 1) for l in lines if "=" in l)
        if kv.get("ext:file") != "10000":
            raise RuntimeError(f"Extended FileOps expected 10000, got {kv.get('ext:file')!r}")
        for k in ("ext:starray", "ext:string", "ext:aff"):
            if not kv.get(k):
                raise RuntimeError(f"Extended missing output for {k}: {out}")
        return ms, {"kind": "extended", "values": kv}

    if kind == "http_server":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=180)
        kv = {}
        for line in out.strip().splitlines():
            line = line.strip()
            if line.startswith("http:") and "=" in line:
                k, v = line[5:].split("=", 1)
                kv[k] = v
        exp_map = json.loads((ROOT / "bin/ci/oracles.json").read_text(encoding="utf-8"))["http:server"]["values"]
        for k, exp in exp_map.items():
            if kv.get(k) != exp:
                raise RuntimeError(f"http:server oracle mismatch on {k}: got {kv.get(k)!r}, expected {exp!r}")
        return ms, {"kind": "exact_map", "values": kv}

    if kind == "scaling_bend2_3tier":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=180)
        got = {}
        for line in out.strip().splitlines():
            if "|" in line:
                k, v = line.strip().split("|", 1)
                got[k.strip()] = v.strip()
        for k, exp in BEND2_3TIER_EXPECTED.items():
            if got.get(k) != exp:
                raise RuntimeError(f"scaling_bend2_3tier mismatch on {k}: got {got.get(k)!r}, expected {exp!r}")
        return ms, {"kind": "scaling_checksums", "values": got}

    if kind == "scaling_bend2_16":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=180)
        got = {}
        for line in out.strip().splitlines():
            parts = line.strip().split("|")
            if len(parts) == 3:
                got[parts[0].strip()] = parts[1].strip()
        for k, exp in BEND2_16_SMALL_EXPECTED.items():
            if got.get(k) != exp:
                raise RuntimeError(f"scaling_bend2_16 mismatch on {k}: got {got.get(k)!r}, expected {exp!r}")
        return ms, {"kind": "scaling_checksums", "values": got}

    if kind == "scaling_sha3":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=180)
        rows = {}
        for line in out.strip().splitlines():
            parts = line.strip().split("|")
            if len(parts) == 3:
                rows[parts[0].strip()] = parts[1].strip()
        if len(rows) < 5:
            raise RuntimeError(f"scaling_sha3 expected 5 rows, got {rows}")
        return ms, {"kind": "exact_map", "values": rows}

    if kind == "scaling_linalg":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=180)
        rows = {}
        for line in out.strip().splitlines():
            if "|" in line:
                k, v = line.strip().split("|", 1)
                rows[k.strip()] = v.strip()
        if len(rows) < 6:
            raise RuntimeError(f"scaling_linalg expected 6 rows, got {rows}")
        return ms, {"kind": "exact_map", "values": rows}

    if kind == "rewrite":
        return _run_rewrite_workload(target_spec["rewrite"], run_prefix, tdir, run_env)

    raise ValueError(f"Unhandled target kind: {kind}")


def _run_rewrite_workload(rw_name, run_prefix, tdir, run_env):
    rw_dir = ROOT / "rewrites" / rw_name
    total_ms = 0.0
    outputs = []

    if rw_name == "purs-symfony-expression-language":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-cmark":
        ms1, out1, _, _ = run_cmd(run_prefix + ["--parity", str(rw_dir / "spec.json")], cwd=tdir, env=run_env, timeout=120)
        ms2, out2, _, _ = run_cmd(run_prefix + ["--bench", str(rw_dir / "bench/corpus.md"), "--iters", "2"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms1 + ms2
        outputs.append("parity:" + strip_timing(out1))
        outputs.append("bench:" + strip_timing(out2))

    elif rw_name == "purs-toml":
        ms, out, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "test/fixtures/bench-large.toml"), "5"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-jq":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-prettier":
        ms, out, _, _ = run_cmd(run_prefix, cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-acorn":
        ms1, out1, _, _ = run_cmd(run_prefix + ["selftest"], cwd=tdir, env=run_env, timeout=120)
        ms2, out2, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "fixtures/bench_bundle.js"), "2"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms1 + ms2
        outputs.append("selftest:" + strip_timing(out1))
        outputs.append("bench:" + strip_timing(out2))

    elif rw_name == "purs-ajv":
        ms1, out1, _, _ = run_cmd(run_prefix + ["selftest"], cwd=tdir, env=run_env, timeout=120)
        ms2, out2, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "fixtures/bench_workload.json"), "5"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms1 + ms2
        outputs.append("selftest:" + strip_timing(out1))
        outputs.append("bench:" + strip_timing(out2))

    elif rw_name == "purs-postcss":
        ms1, out1, _, _ = run_cmd(run_prefix + ["selftest"], cwd=tdir, env=run_env, timeout=120)
        ms2, out2, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "fixtures/bench_app.css"), "5"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms1 + ms2
        outputs.append("selftest:" + strip_timing(out1))
        outputs.append("bench:" + strip_timing(out2))

    elif rw_name == "purs-json":
        ms1, out1, _, _ = run_cmd(run_prefix + ["selftest"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms1
        outputs.append("selftest:" + strip_timing(out1))
        for cname in ("twitter.json", "citm_catalog.json", "canada.json"):
            cpath = rw_dir / "fixtures/corpora" / cname
            ms, out, _, _ = run_cmd(run_prefix + ["bench-dom", str(cpath), "1"], cwd=tdir, env=run_env, timeout=120)
            total_ms += ms
            outputs.append(f"{cname}:" + strip_timing(out))

    elif rw_name == "purs-csv":
        ms1, out1, _, _ = run_cmd(run_prefix + ["selftest"], cwd=tdir, env=run_env, timeout=120)
        ms2, out2, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "fixtures/rfc4180_complex.csv"), "5"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms1 + ms2
        outputs.append("selftest:" + strip_timing(out1))
        outputs.append("bench:" + strip_timing(out2))

    elif rw_name == "purs-deflate":
        corpus = ROOT / "rewrites/purs-cmark/bench/corpus.md"
        ms, out, _, _ = run_cmd(run_prefix + ["bench", "gzip", "6", "3", str(corpus)], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-lz4":
        ms, out, _, _ = run_cmd(run_prefix + ["bench", "64", "5", "1"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-lodepng":
        raw_path = tdir / "ci_64x64.rgba8"
        png_path = tdir / "ci_64x64.png"
        if not raw_path.exists():
            _write_deterministic_rgba8(raw_path, 64, 64)
        ms1, out1, _, _ = run_cmd(
            run_prefix + ["encode", "64", "64", str(raw_path), str(png_path), "6", "adaptive", "none"],
            cwd=tdir, env=run_env, timeout=120,
        )
        png_sha = hashlib.sha256(png_path.read_bytes()).hexdigest()
        ms2, out2, _, _ = run_cmd(
            run_prefix + ["bench", "2", str(png_path), "6", "adaptive", "none"],
            cwd=tdir, env=run_env, timeout=120,
        )
        total_ms += ms1 + ms2
        outputs.append(f"png_sha256={png_sha}")
        outputs.append("encode:" + strip_timing(out1))
        outputs.append("bench:" + strip_timing(out2))

    elif rw_name == "purs-simdjson":
        ms1, out1, _, _ = run_cmd(run_prefix + ["selftest"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms1
        outputs.append("selftest:" + strip_timing(out1))
        for cname in ("twitter.json", "citm_catalog.json", "canada.json"):
            cpath = ROOT / "rewrites/purs-json/fixtures/corpora" / cname
            ms, out, _, _ = run_cmd(run_prefix + ["bench", str(cpath), "2"], cwd=tdir, env=run_env, timeout=120)
            total_ms += ms
            outputs.append(f"{cname}:" + strip_timing(out))

    elif rw_name == "purs-pygments":
        ms, out, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "fixtures/manifest.json"), "2"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-jinja":
        ms, out, _, _ = run_cmd(
            run_prefix + ["bench", str(rw_dir / "fixtures/bench_templates.json"), "catalog.html", str(rw_dir / "fixtures/bench_context.json"), "5"],
            cwd=tdir, env=run_env, timeout=120,
        )
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-symfony-yaml":
        ms, out, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "test/fixtures/bench-large.yaml"), "3"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-black":
        ms, out, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "fixtures/bench_app.py"), "2"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-salmon":
        graphs = [
            ("chain", "5000", "7", "0"),
            ("fan", "5000", "7", "0"),
            ("tree2", "5000", "7", "0"),
            ("diamonds2", "5000", "7", "0"),
            ("layered8x2", "5000", "7", "0"),
            ("random8x3", "5000", "7", "0"),
            ("random8x3", "3001", "7", "100"),
            ("dense32", "801", "7", "0"),
        ]
        for shape, size, seed, coll in graphs:
            ms, out, _, _ = run_cmd(
                run_prefix + ["mem", "compact", shape, size, seed, coll, "vertices"],
                cwd=tdir, env=run_env, timeout=120,
            )
            total_ms += ms
            digest_line = next((l.strip() for l in out.splitlines() if l.startswith("nodes=")), strip_timing(out))
            outputs.append(f"{shape}:{size}:{coll} -> {digest_line}")

    elif rw_name == "purs-pandoc":
        md_files = sorted(glob.glob(str(rw_dir / "fixtures/*.md")))
        if len(md_files) != 12:
            raise RuntimeError(f"Expected 12 pandoc fixtures, found {len(md_files)}")
        for mf in md_files:
            ms, out, _, _ = run_cmd(run_prefix + ["render", mf], cwd=tdir, env=run_env, timeout=120)
            total_ms += ms
            outputs.append(f"render:{Path(mf).name}:{sha256_text(out)}:{len(out)}")
        ms_b, out_b, _, _ = run_cmd(run_prefix + ["bench", "--iters", "2"] + md_files, cwd=tdir, env=run_env, timeout=120)
        total_ms += ms_b
        outputs.append("bench:" + strip_timing(out_b))

    elif rw_name == "purs-dhall":
        ms, out, _, _ = run_cmd(run_prefix + ["bench", str(rw_dir / "fixtures"), "5"], cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    elif rw_name == "purs-hadolint":
        dfiles = sorted(glob.glob(str(rw_dir / "fixtures/*.Dockerfile")))
        if len(dfiles) != 30:
            raise RuntimeError(f"Expected 30 hadolint fixtures, found {len(dfiles)}")
        ms, out, _, _ = run_cmd(run_prefix + ["bench", "--iters", "2"] + dfiles, cwd=tdir, env=run_env, timeout=120)
        total_ms += ms
        outputs.append(strip_timing(out))

    else:
        raise ValueError(f"No workload handler registered for rewrite '{rw_name}'")

    joined = strip_timing("\n".join(outputs), tdir=tdir)
    return total_ms, {
        "kind": "rewrite_sha256",
        "sha256": sha256_text(joined),
        "preview": joined[:240],
    }


def _verify_oracle(target_spec, sig, oracles, record_oracles):
    tid = target_spec["id"]
    if record_oracles:
        return True, "recorded"
    if not oracles or tid not in oracles:
        # Self-validating targets (app_wip, json_expected, scaling_bend2_*, extended) already threw on mismatch
        if sig.get("kind") in ("app_wip", "json_expected", "scaling_checksums", "extended"):
            return True, "self-verified"
        return False, f"missing locked oracle in oracles.json for '{tid}'"

    exp = oracles[tid]
    if sig.get("kind") == "rewrite_sha256":
        if sig.get("sha256") != exp.get("sha256"):
            return False, (
                f"SHA-256 parity mismatch: got {sig.get('sha256')} != expected {exp.get('sha256')}\n"
                f"  got preview:      {sig.get('preview', '')!r}\n"
                f"  expected preview: {exp.get('preview', '')!r}"
            )
        return True, f"sha256={sig['sha256'][:12]}"
    if sig.get("kind") == "exact":
        if sig.get("text") != exp.get("text"):
            return False, f"exact output mismatch: got {sig.get('text')!r} != expected {exp.get('text')!r}"
        return True, "exact match"
    if sig.get("kind") == "exact_map":
        if sig.get("values") != exp.get("values"):
            return False, f"map mismatch: got {sig.get('values')!r} != expected {exp.get('values')!r}"
        return True, f"{len(sig.get('values', {}))} rows match"
    return True, "verified"


def parse_shard(spec):
    m = re.match(r"^(\d+)/(\d+)$", spec.strip())
    if not m:
        raise ValueError(f"Invalid --shard '{spec}', expected INDEX/TOTAL (e.g. 0/3)")
    idx, total = int(m.group(1)), int(m.group(2))
    if total < 1 or idx < 0 or idx >= total:
        raise ValueError(f"Out-of-range --shard '{spec}'")
    return idx, total


def format_summary_md(report):
    lines = [
        f"### Polypurs CI Coverage & Guardrail (`{report['backend']}`)",
        "",
        f"- **Category:** `{report['category']}` | **Shard:** `{report['shard']}` | **Profiles:** `{','.join(report['profiles'])}`",
        f"- **README sync check:** `{'PASS' if report['sync_ok'] else 'FAIL'}` ({report['manifest_target_count']} README targets, {report['manifest_exclusion_count']} explicit exclusions)",
        f"- **Universal probe:** `{report['probe_kind']}` (cpu=`{report['probe_cpu_ms']:.2f} ms`, mem=`{report['probe_mem_ms']:.2f} ms`, composite=`{report['probe_composite_ms']:.2f} ms`)",
        "",
        "| Target | Profile | Staged | Compile (ms / norm) | Runtime (ms / norm) | Artifact (KB) | Oracle | Verdict |",
        "| --- | --- | ---: | ---: | ---: | ---: | --- | --- |",
    ]
    for r in report["results"]:
        cn = f"{r['compile_norm']:.2f}x" if r.get("compile_norm") is not None else "-"
        rn = f"{r['runtime_norm']:.4f}x" if r.get("runtime_norm") is not None else "-"
        ok_sym = "PASS" if r["oracle_ok"] else "FAIL"
        verdict = r.get("verdict", "pass").upper()
        lines.append(
            f"| `{r['id']}` | `{r['profile']}` | {r['staged_modules']} | "
            f"{r['compile_ms']:.0f} / {cn} | {r['runtime_ms']:.2f} / {rn} | "
            f"{r['artifact_bytes']/1024:.1f} | {ok_sym} ({r['oracle_detail']}) | **{verdict}** |"
        )
    if report["warnings"]:
        lines.append("")
        lines.append("#### Warnings (>= +5%)")
        for w in report["warnings"]:
            lines.append(f"- `{w['target']}` ({w['kind']}): {w['reason']}")
    if report["failures"]:
        lines.append("")
        lines.append("#### Blocking Failures")
        for f in report["failures"]:
            lines.append(f"- `{f['target']}` ({f['kind']}): {f['reason']}")
    return "\n".join(lines) + "\n"


def main(argv=None):
    ap = argparse.ArgumentParser(description="Polypurs unified README-driven CI suite runner.")
    ap.add_argument("--backend", required=True, choices=["purust", "gopurs", "purjs", "phpurs", "pypurs", "puruby", "javapurs", "sharpurs"])
    ap.add_argument("--compiler", required=True, help="Path to backend compiler binary or .js bundle.")
    ap.add_argument("--base-compiler", help="Optional baseline compiler for Pass-2 paired ABBA escalation.")
    ap.add_argument("--lib-root", help="Directory containing <backend>-* FFI library checkouts.")
    ap.add_argument("--pbo-dir", help="Path to purescript-backend-optimizer checkout (for core:json-typed-ast).")
    ap.add_argument("--spago-cache", help="Shared directory for PureScript registry .spago/p cache.")
    ap.add_argument("--spago-bin", help="Explicit path to spago binary.")
    ap.add_argument("--build-cache", help="Shared directory for Cargo/Go build caches across targets.")
    ap.add_argument("--category", choices=["all", "core", "core-extra", "extended", "scaling", "rewrites"], default="all")
    ap.add_argument("--target", action="append", help="Optional explicit target ID filter (repeatable).")
    ap.add_argument("--shard", default="0/1", help="Shard spec INDEX/TOTAL (default: 0/1).")
    ap.add_argument("--profiles", default="release", help="Comma-separated profiles: release, dev, or release,dev.")
    ap.add_argument("--rounds", type=int, default=3, help="Interleaved measurement rounds per target (default: 3).")
    ap.add_argument("--check-sync", action="store_true", default=True, help="Enforce 100%% README.md sync (default: true).")
    ap.add_argument("--oracles", default=str(ORACLES_PATH), help="Path to locked oracles.json.")
    ap.add_argument("--record-oracles", help="Write/merge freshly computed deterministic oracles into this JSON file.")
    ap.add_argument("--baseline", help="Optional baseline JSON for Layer-1 size & Layer-2 normalized thresholds.")
    ap.add_argument("--write-baseline", help="Write normalized baseline JSON from this run.")
    ap.add_argument("--json", help="Write detailed JSON report to this path.")
    ap.add_argument("--summary-file", help="Append Markdown CI summary to this path (e.g. $GITHUB_STEP_SUMMARY).")
    args = ap.parse_args(argv)

    manifest = build_manifest(args.backend)
    if args.check_sync and not manifest["sync_ok"]:
        print("[polypurs-ci] ERROR: polypurs/README.md is out of sync with CI manifest!", file=sys.stderr)
        for u in manifest["unmapped"]:
            print(f"  UNMAPPED: {u}", file=sys.stderr)
        for mp in manifest["missing_paths"]:
            print(f"  MISSING PATH: {mp}", file=sys.stderr)
        return 1

    targets = list(manifest["targets"])
    if args.category != "all":
        targets = [t for t in targets if t["category"] == args.category]
    if args.target:
        wanted = set(args.target)
        by_id = {t["id"]: t for t in targets}
        from readme_manifest import TARGET_REGISTRY  # noqa: E402
        for tid in wanted:
            if tid not in by_id and tid in TARGET_REGISTRY:
                by_id[tid] = {"id": tid, **TARGET_REGISTRY[tid]}
        targets = [by_id[tid] for tid in sorted(wanted) if tid in by_id]
        missing = wanted - set(by_id)
        if missing:
            print(f"[polypurs-ci] ERROR: Unknown target(s) for {args.backend}: {sorted(missing)}", file=sys.stderr)
            return 1

    shard_idx, shard_total = parse_shard(args.shard)
    selected_targets = assign_shards(targets, shard_total)[shard_idx] if targets else []
    profiles = [p.strip() for p in args.profiles.split(",") if p.strip()]

    oracles = {}
    if Path(args.oracles).is_file():
        oracles = json.loads(Path(args.oracles).read_text(encoding="utf-8"))
    baseline = {}
    if args.baseline and Path(args.baseline).is_file():
        baseline = json.loads(Path(args.baseline).read_text(encoding="utf-8"))

    work_root = Path(tempfile.mkdtemp(prefix=f"polypurs-ci-{args.backend}-"))
    spago_cache = Path(args.spago_cache) if args.spago_cache else (work_root / "spago-cache")
    build_cache = Path(args.build_cache) if args.build_cache else (work_root / "build-cache")
    cal = UniversalCalibrator(cache_dir=work_root / "cal")

    try:
        init_probe = cal.run_probe()
        spago_p = ensure_spago_packages(spago_cache, spago_bin=args.spago_bin)
        mod_index = ModuleIndex(args.backend, spago_p, lib_root=args.lib_root, pbo_dir=args.pbo_dir)

        print(
            f"[polypurs-ci] backend={args.backend} category={args.category} shard={args.shard} "
            f"targets={len(selected_targets)} profiles={profiles} "
            f"probe={init_probe['kind']}(cpu={init_probe['cpu_ms']:.1f}ms,mem={init_probe['mem_ms']:.1f}ms)",
            flush=True,
        )

        results = []
        warnings = []
        failures = []
        recorded_oracles = dict(oracles)
        out_baseline = dict(baseline)
        out_baseline.setdefault("schema", 1)
        out_baseline["backend"] = args.backend
        out_baseline.setdefault("targets", {})

        for tspec in selected_targets:
            for prof in profiles:
                print(f"[polypurs-ci] -> {tspec['id']} ({prof})...", flush=True)
                try:
                    res = prepare_and_run_target(
                        tspec,
                        args.backend,
                        args.compiler,
                        mod_index,
                        work_root,
                        profile=prof,
                        shared_build_cache=build_cache,
                        calibrator=cal,
                        oracles=oracles,
                        record_oracles=bool(args.record_oracles),
                        run_rounds=args.rounds,
                    )
                except Exception as exc:
                    print(f"[polypurs-ci] FAIL {tspec['id']} ({prof}): {exc}", file=sys.stderr, flush=True)
                    results.append({
                        "id": tspec["id"],
                        "category": tspec["category"],
                        "profile": prof,
                        "staged_modules": 0,
                        "artifact_bytes": 0,
                        "compile_ms": 0.0,
                        "compile_norm": None,
                        "runtime_ms": 0.0,
                        "runtime_norm": None,
                        "oracle_ok": False,
                        "oracle_detail": str(exc)[:180],
                        "verdict": "fail",
                    })
                    failures.append({"target": f"{tspec['id']}:{prof}", "kind": "execution", "reason": str(exc)})
                    continue

                if args.record_oracles:
                    recorded_oracles[tspec["id"]] = res["oracle_sig"]

                verdict = "pass"
                if not res["oracle_ok"]:
                    verdict = "fail"
                    failures.append({"target": f"{tspec['id']}:{prof}", "kind": "oracle", "reason": res["oracle_detail"]})

                # Evaluate against baseline (Layer 1 size + Layer 2 Pass 1 + conditional Pass 2 ABBA)
                b_key = f"{tspec['id']}:{prof}"
                b_entry = baseline.get("targets", {}).get(b_key)
                if b_entry and res["oracle_ok"]:
                    size_ev = evaluate_metric(
                        b_key, "code_size", res["artifact_bytes"], b_entry.get("artifact_bytes"),
                    )
                    if size_ev["status"] == "fail":
                        verdict = "fail"
                        failures.append({"target": b_key, "kind": "code_size", "reason": size_ev["reason"]})
                    elif size_ev["status"] == "warn":
                        warnings.append({"target": b_key, "kind": "code_size", "reason": size_ev["reason"]})

                    comp_ev = evaluate_metric(
                        b_key, "compile", res["compile_norm"], b_entry.get("compile_norm"),
                        raw_delta=(res["compile_ms"] - b_entry.get("compile_ms", 0.0)),
                    )
                    if comp_ev["status"] == "fail":
                        verdict = "fail"
                        failures.append({"target": b_key, "kind": "compile", "reason": comp_ev["reason"]})
                    elif comp_ev["status"] == "warn":
                        warnings.append({"target": b_key, "kind": "compile", "reason": comp_ev["reason"]})

                    rt_ev = evaluate_metric(
                        b_key, "runtime", res["runtime_norm"], b_entry.get("runtime_norm"),
                        raw_delta=(res["runtime_ms"] - b_entry.get("runtime_ms", 0.0)),
                    )
                    # Pass 2 conditional paired ABBA escalation when Pass 1 crosses alert threshold
                    if rt_ev.get("needs_ab") and args.base_compiler:
                        print(f"[polypurs-ci]    Pass-1 alert on {b_key} ({rt_ev['reason']}); escalating to paired ABBA...", flush=True)
                        base_out = work_root / f"ab_base_{tspec['id'].replace(':', '_')}_{prof}"
                        base_prefix, _, _ = compile_target(
                            args.backend, args.base_compiler, res["_entry_module"],
                            res["_stage_dir"], base_out, profile=prof,
                            shared_build_cache=build_cache,
                        )
                        ab = run_paired_ab(
                            lambda: _run_target_workload(tspec, base_prefix, Path(res["_tdir"]), res["_run_env"]),
                            lambda: _run_target_workload(tspec, res["_run_prefix"], Path(res["_tdir"]), res["_run_env"]),
                            pairs=DEFAULT_THRESHOLDS["ab_pairs"],
                            warmup_pairs=DEFAULT_THRESHOLDS["ab_warmup_pairs"],
                        )
                        rt_ev = evaluate_metric(
                            b_key, "runtime", res["runtime_norm"], b_entry.get("runtime_norm"),
                            ab_result=ab,
                        )
                        res["ab_escalation"] = {k: v for k, v in ab.items() if not k.endswith("_payload")}
                        print(f"[polypurs-ci]    Pass-2 ABBA verdict: {rt_ev['status'].upper()} ({rt_ev['reason']})", flush=True)

                    if rt_ev["status"] == "fail":
                        verdict = "fail"
                        failures.append({"target": b_key, "kind": "runtime", "reason": rt_ev["reason"]})
                    elif rt_ev["status"] == "warn":
                        if verdict == "pass":
                            verdict = "warn"
                        warnings.append({"target": b_key, "kind": "runtime", "reason": rt_ev["reason"]})

                out_baseline["targets"][b_key] = {
                    "artifact_bytes": res["artifact_bytes"],
                    "compile_ms": res["compile_ms"],
                    "compile_norm": res["compile_norm"],
                    "runtime_ms": res["runtime_ms"],
                    "runtime_norm": res["runtime_norm"],
                }

                clean_res = {k: v for k, v in res.items() if not k.startswith("_") and k != "oracle_sig"}
                clean_res["verdict"] = verdict
                results.append(clean_res)
                print(
                    f"[polypurs-ci]    {verdict.upper():4s} {tspec['id']} ({prof}): "
                    f"compile={res['compile_ms']:.0f}ms runtime={res['runtime_ms']:.2f}ms "
                    f"oracle={res['oracle_detail']}",
                    flush=True,
                )

        if args.record_oracles:
            Path(args.record_oracles).write_text(json.dumps(recorded_oracles, indent=2, sort_keys=True) + "\n", encoding="utf-8")
            print(f"[polypurs-ci] Recorded {len(recorded_oracles)} oracles to {args.record_oracles}", flush=True)

        if args.write_baseline:
            Path(args.write_baseline).write_text(json.dumps(out_baseline, indent=2, sort_keys=True) + "\n", encoding="utf-8")
            print(f"[polypurs-ci] Wrote baseline to {args.write_baseline}", flush=True)

        report = {
            "schema": 1,
            "backend": args.backend,
            "category": args.category,
            "shard": args.shard,
            "profiles": profiles,
            "sync_ok": manifest["sync_ok"],
            "manifest_target_count": manifest["target_count"],
            "manifest_exclusion_count": len(manifest["exclusions"]),
            "probe_kind": init_probe["kind"],
            "probe_cpu_ms": init_probe["cpu_ms"],
            "probe_mem_ms": init_probe["mem_ms"],
            "probe_composite_ms": init_probe["composite_ms"],
            "results": results,
            "warnings": warnings,
            "failures": failures,
            "passed": len(failures) == 0,
        }

        if args.json:
            Path(args.json).parent.mkdir(parents=True, exist_ok=True)
            Path(args.json).write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

        md = format_summary_md(report)
        if args.summary_file:
            with open(args.summary_file, "a", encoding="utf-8") as sf:
                sf.write("\n" + md)

        if failures:
            print(f"[polypurs-ci] FAILED: {len(failures)} blocking failure(s), {len(warnings)} warning(s).", file=sys.stderr)
            return 1
        print(f"[polypurs-ci] PASSED: {len(results)} run(s), {len(warnings)} warning(s).")
        return 0
    finally:
        cal.close()
        shutil.rmtree(work_root, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())
