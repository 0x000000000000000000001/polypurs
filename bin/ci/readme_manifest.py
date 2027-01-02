#!/usr/bin/env python3
"""Single source of truth for CI coverage driven dynamically by polypurs/README.md.

Parses every runtime benchmark table in polypurs/README.md:
  - Core stresstest benchmark results (153 cases: 150 cases.json + ArrayIndexing, JsonDecoding, JsonTypedAst)
  - Adaptive Multi-Core & GPU Scaling (3tier, Bend 2, Bend 2 16/16, SHA3-256, Linear Algebra)
  - Extended benchmark results (FileOps, STArray, StringOps, AffOperations, Parallelism)
  - Application runtime benchmark results (explicitly tracked or explicitly justified exclusions)
  - Rewrite benchmark results (From PHP, From Go, From JS/TS, From Rust, From C/C++,
    From Python, From Haskell, From Blood, and any future From <Lang> section)

For a requested `--backend <name>` (or `all`), extracts every non-TODO / non-WIP
measured entry and resolves it into a deterministic runnable CI target (or an
explicitly documented exclusion). `--check-sync` fails non-zero whenever ANY
measured row in README.md is not wired into CI.
"""

import argparse
import json
import re
import sys
from pathlib import Path

sys.dont_write_bytecode = True

ROOT = Path(__file__).resolve().parents[2]
README_PATH = ROOT / "README.md"
CASES_JSON_PATH = ROOT / "bin/benchmark/cases.json"

ALL_BACKENDS = [
    "purust",
    "gopurs",
    "purjs",
    "phpurs",
    "pypurs",
    "puruby",
    "purwgsl",
    "javapurs",
    "sharpurs",
]

UNMEASURED_TOKENS = {"", "-", "\u2014", "(todo)", "(wip)", "coming soon...", "n/a"}

# Explicit, documented exclusions for README rows that are NOT self-contained inside polypurs.
# Every exclusion MUST carry a concrete `reason` and `covered_by` reference; silent skipping is forbidden.
EXPLICIT_EXCLUSIONS = {
    "application:cst-corpus": {
        "reason": "External purescript-language-cst-parser corpus benchmark (not vendored inside polypurs).",
        "covered_by": "Each backend's own self-compilation / CST library test suite.",
    },
    "application:cst-fixture": {
        "reason": "External purescript-language-cst-parser fixture benchmark (not vendored inside polypurs).",
        "covered_by": "Each backend's own self-compilation / CST library test suite.",
    },
    "application:tidy-single": {
        "reason": "External purescript-tidy application benchmark (not vendored inside polypurs).",
        "covered_by": "External application benchmark; core CST/string/record patterns covered by Core & Rewrites.",
    },
    "application:tidy-10x": {
        "reason": "External purescript-tidy 10-iteration application benchmark (not vendored inside polypurs).",
        "covered_by": "External application benchmark; core CST/string/record patterns covered by Core & Rewrites.",
    },
    "application:b8x": {
        "reason": "Private production application corpus (cannot be cloned in public CI without secret credentials).",
        "covered_by": "Dedicated sanitized private-corpus-gate CI workflow on purust, gopurs, purjs, phpurs, and pypurs.",
    },
    "application:gopurs-50-pkgs": {
        "reason": "Cross-repository 50-package compiler benchmark.",
        "covered_by": "gopurs CI 52-library modtest matrix and purjs/phpurs/purust multi-library CI shards.",
    },
    "application:phpurs-20-projects": {
        "reason": "Cross-repository 20-project compiler benchmark.",
        "covered_by": "phpurs CI 51-port library suite and self-compile-corpus gate.",
    },
}

# Runnable target registry. Every measured README item MUST resolve to one of these IDs
# (or to an EXPLICIT_EXCLUSIONS ID above), otherwise `--check-sync` fails immediately.
TARGET_REGISTRY = {
    # --- Core ---
    "core:app-wip": {
        "category": "core",
        "kind": "core_app_wip",
        "path": "bin/benchmark/cases.json",
        "weight": 10,
        "description": "Unified Core stresstest suite (cases.json, 150 pure computational benchmarks)",
    },
    "core:array-indexing": {
        "category": "core-extra",
        "kind": "core_array_indexing",
        "path": "src/core/Test/ArrayIndexing/ArrayIndexing.purs",
        "weight": 2,
        "description": "Core Array Indexing (nativeReads + boxedReads checksum parity)",
    },
    "core:json-decoding": {
        "category": "core-extra",
        "kind": "core_json_decoding",
        "path": "src/core/Test/JsonDecoding/JsonDecoding.purs",
        "weight": 3,
        "description": "Core JSON Decoding (parse + decode + combined SHA-256 parity vs expected.json)",
    },
    "core:json-typed-ast": {
        "category": "core-extra",
        "kind": "core_json_typed_ast",
        "path": "src/core/Test/JsonTypedAst/JsonTypedAst.purs",
        "weight": 4,
        "description": "Core JSON to Typed AST (CoreFn parse + decode + combined SHA-256 parity vs expected.json)",
    },
    # --- Adaptive Scaling ---
    "scaling:3tier": {
        "category": "scaling",
        "kind": "scaling_bend2_3tier",
        "path": "src/scaling/bend2/ScalingBend2.purs",
        "weight": 4,
        "description": "Adaptive Scaling 3-tier suite (gameoflife, mandelbrot, merkle, f64-wave exact checksums)",
    },
    "scaling:bend2": {
        "category": "scaling",
        "kind": "scaling_bend2_3tier",
        "path": "src/scaling/bend2/ScalingBend2.purs",
        "weight": 3,
        "description": "Bend 2 GPU comparison suite (gameoflife, mandelbrot, merkle exact checksums)",
    },
    "scaling:bend2-16": {
        "category": "scaling",
        "kind": "scaling_bend2_16",
        "path": "src/scaling/bend2-16/Small.purs",
        "weight": 6,
        "description": "Bend 2 Full Suite 16/16 (all 16 benchmark modules compiled & checksum-verified)",
    },
    "scaling:sha3": {
        "category": "scaling",
        "kind": "scaling_sha3",
        "path": "src/scaling/showcase-sha3/ShowcaseSha3.purs",
        "weight": 4,
        "description": "Adaptive Scaling SHA3-256 0-FFI suite (stream + batch exact checksums)",
    },
    "scaling:linalg": {
        "category": "scaling",
        "kind": "scaling_linalg",
        "path": "src/scaling/showcase-linalg/ShowcaseLinAlg.purs",
        "weight": 5,
        "description": "Adaptive Scaling Linear Algebra & Vectors (dot/vec/matmul Int/f64/f32 exact checksums)",
    },
    # --- Extended ---
    "extended:app-x": {
        "category": "extended",
        "kind": "extended_suite",
        "path": "src/extended/AppX.purs",
        "weight": 4,
        "description": "Extended suite (FileOps, STArray, StringOps, AffOperations, Parallelism where measured)",
    },
    # --- HTTP Server ---
    "http:server": {
        "category": "extended",
        "kind": "http_server",
        "path": "src/http/src/Http.purs",
        "weight": 3,
        "description": "Multi-runtime HTTP/1.1 server (request parsing, routing, mixed Record+JSON, computeWork oracle)",
    },
    # --- Rewrites (all 19 currently measured + ready for any future rewrite) ---
    "rewrite:purs-symfony-expression-language": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-symfony-expression-language",
        "path": "rewrites/purs-symfony-expression-language",
        "entry": "Main",
        "weight": 3,
        "description": "From PHP: symfony/expression-language rewrite (8 API operations)",
    },
    "rewrite:purs-cmark": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-cmark",
        "path": "rewrites/purs-cmark",
        "entry": "Test.Main",
        "weight": 4,
        "description": "From Go/JS/Rust: CommonMark 0.31.2 rewrite (spec parity + 115 KB corpus)",
    },
    "rewrite:purs-toml": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-toml",
        "path": "rewrites/purs-toml",
        "entry": "Main",
        "weight": 4,
        "description": "From Go: go-toml v1.0 parse+encode rewrite (37.7 KB fixture)",
    },
    "rewrite:purs-jq": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-jq",
        "path": "rewrites/purs-jq",
        "entry": "Main",
        "weight": 4,
        "description": "From Go: gojq 4-query filter VM rewrite",
    },
    "rewrite:purs-prettier": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-prettier",
        "path": "rewrites/purs-prettier",
        "entry": "Main",
        "weight": 5,
        "description": "From JS/TS: Prettier Doc IR formatter rewrite (JSON+TS width 80 & 40)",
    },
    "rewrite:purs-acorn": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-acorn",
        "path": "rewrites/purs-acorn",
        "entry": "Main",
        "weight": 5,
        "description": "From JS/TS: Acorn ES2022 ESTree parser rewrite (150.8 KB bundle)",
    },
    "rewrite:purs-ajv": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-ajv",
        "path": "rewrites/purs-ajv",
        "entry": "Main",
        "weight": 4,
        "description": "From JS/TS: Ajv JSON Schema Draft-07 validator rewrite (4 schemas, 2k docs)",
    },
    "rewrite:purs-postcss": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-postcss",
        "path": "rewrites/purs-postcss",
        "entry": "Main",
        "weight": 4,
        "description": "From JS/TS: PostCSS parse+transform+stringify rewrite (130.5 KB CSS)",
    },
    "rewrite:purs-json": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-json",
        "path": "rewrites/purs-json",
        "entry": "Main",
        "weight": 4,
        "description": "From Rust: serde_json DOM parse+stringify rewrite (twitter+citm+canada)",
    },
    "rewrite:purs-csv": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-csv",
        "path": "rewrites/purs-csv",
        "entry": "Main",
        "weight": 3,
        "description": "From Rust: rust-csv RFC 4180 streaming CSV parser rewrite",
    },
    "rewrite:purs-deflate": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-deflate",
        "path": "rewrites/purs-deflate",
        "entry": "Main",
        "weight": 4,
        "description": "From C/C++: libdeflate/zlib DEFLATE+gzip L6 roundtrip+CRC32 rewrite",
    },
    "rewrite:purs-lz4": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-lz4",
        "path": "rewrites/purs-lz4",
        "entry": "Main",
        "weight": 3,
        "description": "From C/C++: lz4 frame roundtrip+xxHash32 rewrite",
    },
    "rewrite:purs-lodepng": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-lodepng",
        "path": "rewrites/purs-lodepng",
        "entry": "Main",
        "weight": 4,
        "description": "From C/C++: lodepng PNG encode+decode+CRC32 rewrite",
    },
    "rewrite:purs-simdjson": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-simdjson",
        "path": "rewrites/purs-simdjson",
        "entry": "Main",
        "weight": 4,
        "description": "From C/C++: simdjson flat-tape JSON parse+walk rewrite",
    },
    "rewrite:purs-pygments": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-pygments",
        "path": "rewrites/purs-pygments",
        "entry": "Main",
        "weight": 4,
        "description": "From Python: Pygments syntax highlighter HTML rewrite",
    },
    "rewrite:purs-jinja": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-jinja",
        "path": "rewrites/purs-jinja",
        "entry": "Main",
        "weight": 4,
        "description": "From Python: Jinja2 template engine rewrite (catalog.html 240 items)",
    },
    "rewrite:purs-symfony-yaml": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-symfony-yaml",
        "path": "rewrites/purs-symfony-yaml",
        "entry": "Main",
        "weight": 4,
        "description": "From Python/PHP: YAML parse+dump rewrite (bench-large.yaml)",
    },
    "rewrite:purs-black": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-black",
        "path": "rewrites/purs-black",
        "entry": "Main",
        "weight": 5,
        "description": "From Python: Black Python 3 CST/AST formatter rewrite",
    },
    "rewrite:purs-salmon": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-salmon",
        "path": "rewrites/purs-salmon",
        "entry": "Main",
        "weight": 5,
        "description": "From Haskell: salmon DAG fold rewrite (DagCompact + round1 digests)",
    },
    "rewrite:purs-pandoc": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-pandoc",
        "path": "rewrites/purs-pandoc",
        "entry": "Main",
        "weight": 6,
        "description": "From Haskell: Pandoc CommonMark -> AST -> 4 filters -> HTML5 12/12 parity",
    },
    "rewrite:purs-dhall": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-dhall",
        "path": "rewrites/purs-dhall",
        "entry": "Main",
        "weight": 5,
        "description": "From Haskell: Dhall parse + typecheck + NbE + CBOR/SHA-256 8/8 parity",
    },
    "rewrite:purs-hadolint": {
        "category": "rewrites",
        "kind": "rewrite",
        "rewrite": "purs-hadolint",
        "path": "rewrites/purs-hadolint",
        "entry": "Main",
        "weight": 5,
        "description": "From Haskell: Hadolint Dockerfile parser + 65 DL* lint rules (30 files, 348 diags)",
    },
}


def _is_measured_cell(cell):
    cleaned = re.sub(r"<[^>]+>", "", cell or "").strip()
    cleaned = re.sub(r"\*+", "", cleaned).strip()
    low = cleaned.lower()
    if low in UNMEASURED_TOKENS:
        return False
    if "(todo)" in low or "(wip)" in low or "coming soon" in low:
        return False
    # Must contain at least one numeric measurement (e.g., "14.20 ms", "0.19 μs", "11.66 s")
    return bool(re.search(r"\d", cleaned))


def _backends_for_header_cell(cell):
    """Map a README table header column to the backend(s) it measures.

    Excludes FFI-only reference columns (FP-style FFI, imperative FFI) and Fable-bridged
    columns so each pure PureScript backend column is mapped cleanly.
    """
    low = cell.lower()
    if "ffi" in low or "fable" in low or "`--dev`" in low:
        return []
    matched = []
    for bk in ALL_BACKENDS:
        if re.search(rf"\[{re.escape(bk)}\]\(https://github\.com/[^)]+/{re.escape(bk)}\)", cell):
            matched.append(bk)
    return matched


def _strip_md(text):
    text = re.sub(r"<br\s*/?>", " ", text)
    text = re.sub(r"<[^>]+>", "", text)
    text = re.sub(r"\[([^\]]+)\]\([^)]+\)", r"\1", text)
    text = text.replace("`", "").replace("**", "")
    return re.sub(r"\s+", " ", text).strip()


def _load_core_case_labels(root=ROOT):
    cases_path = Path(root) / "bin/benchmark/cases.json"
    if not cases_path.is_file():
        return set()
    return {c["label"] for c in json.loads(cases_path.read_text(encoding="utf-8"))}


def parse_readme_tables(readme_path=README_PATH):
    """Extract all runtime benchmark markdown tables from README.md."""
    lines = Path(readme_path).read_text(encoding="utf-8").splitlines()
    h3 = ""
    h4 = ""
    i = 0
    tables = []
    while i < len(lines):
        line = lines[i]
        if line.startswith("## "):
            h3 = h4 = ""
        elif line.startswith("### "):
            h3 = line[4:].strip()
            h4 = ""
        elif line.startswith("#### "):
            h4 = line[5:].strip()
        elif (
            i + 1 < len(lines)
            and "|" in line
            and re.match(r"^\s*\|?\s*[-:]+(\s*\|\s*[-:]+)+\s*\|?\s*$", lines[i + 1])
        ):
            if not h3.startswith("Compilation times"):
                header = [c.strip() for c in line.strip().strip("|").split("|")]
                rows = []
                j = i + 2
                while j < len(lines) and "|" in lines[j] and lines[j].strip():
                    cells = [c.strip() for c in lines[j].strip().strip("|").split("|")]
                    rows.append(cells)
                    j += 1
                tables.append({"h3": h3, "h4": h4, "header": header, "rows": rows})
                i = j
                continue
        i += 1
    return tables


def _is_data_row(cells):
    if not cells:
        return False
    first = cells[0].strip()
    if not first or first.startswith("↳") or first.startswith("**Total"):
        return False
    joined = " ".join(cells)
    if "**Stable**" in joined or "**WIP**" in joined or "**TODO**" in joined:
        return False
    return True


def _resolve_row(h3, h4, first_cell, core_case_labels):
    """Map a parsed README row to `(target_id, item_label, meta)` or `(None, label, meta)` if unmapped."""
    # 1. Core stresstest tables
    if h3.startswith("Core stresstest"):
        m = re.match(r"\[([^\]]+)\]\(([^)]+)\)", first_cell)
        label = m.group(1).strip() if m else _strip_md(first_cell)
        src_path = m.group(2).strip() if m else ""
        if label in core_case_labels:
            return "core:app-wip", label, {"source": src_path, "section": f"{h3} / {h4}"}
        if label == "Array Indexing":
            return "core:array-indexing", label, {"source": src_path, "section": f"{h3} / {h4}"}
        if label == "JSON Decoding":
            return "core:json-decoding", label, {"source": src_path, "section": f"{h3} / {h4}"}
        if label == "JSON to Typed AST":
            return "core:json-typed-ast", label, {"source": src_path, "section": f"{h3} / {h4}"}
        return None, label, {"source": src_path, "section": f"{h3} / {h4}"}

    # 2. Adaptive Multi-Core & GPU Scaling
    if h3.startswith("Adaptive Multi-Core"):
        label = _strip_md(first_cell)
        m = re.search(r"\(([^)]+\.purs)\)", first_cell)
        src_path = m.group(1) if m else ""
        if h4 == "Scaling Results":
            prefix = label.split("/")[0]
            if prefix in ("gameoflife", "mandelbrot", "merkle", "f64-wave"):
                return "scaling:3tier", label, {"source": src_path, "section": f"{h3} / {h4}"}
        elif h4 == "Bend 2 GPU Comparison":
            prefix = label.split("/")[0]
            if prefix in ("gameoflife", "mandelbrot", "merkle"):
                return "scaling:bend2", label, {"source": src_path, "section": f"{h3} / {h4}"}
        elif h4.startswith("Bend 2 Full Suite"):
            if src_path.startswith("src/scaling/bend2-16/"):
                return "scaling:bend2-16", label, {"source": src_path, "section": f"{h3} / {h4}"}
        elif h4.startswith("SHA3-256"):
            if src_path.startswith("src/scaling/showcase-sha3/"):
                return "scaling:sha3", label, {"source": src_path, "section": f"{h3} / {h4}"}
        elif h4.startswith("Linear Algebra"):
            if src_path.startswith("src/scaling/showcase-linalg/"):
                return "scaling:linalg", label, {"source": src_path, "section": f"{h3} / {h4}"}
        return None, label, {"source": src_path, "section": f"{h3} / {h4}"}

    # 3. Extended benchmark results
    if h3.startswith("Extended benchmark"):
        m = re.match(r"\[([^\]]+)\]\(([^)]+)\)", first_cell)
        label = m.group(1).strip() if m else _strip_md(first_cell)
        src_path = m.group(2).strip() if m else ""
        if label in ("File I/O", "STArray Operations", "String Operations", "Aff Operations", "Parallelism"):
            return "extended:app-x", label, {"source": src_path, "section": f"{h3} / {h4}"}
        return None, label, {"source": src_path, "section": f"{h3} / {h4}"}

    # 3b. HTTP Server benchmark results
    if h3.startswith("HTTP Server benchmark"):
        m = re.match(r"\[([^\]]+)\]\(([^)]+)\)", first_cell)
        label = m.group(1).strip() if m else _strip_md(first_cell)
        src_path = m.group(2).strip() if m else ""
        if src_path.startswith("src/http/"):
            return "http:server", label, {"source": src_path, "section": f"{h3} / {h4}"}
        return None, label, {"source": src_path, "section": f"{h3} / {h4}"}

    # 4. Application runtime benchmark results
    if h3.startswith("Application runtime"):
        label = _strip_md(first_cell)
        low = label.lower()
        if "cst" in low and "corpus" in low:
            return "application:cst-corpus", label, {"section": f"{h3} / {h4}"}
        if "cst" in low and "fixture" in low:
            return "application:cst-fixture", label, {"section": f"{h3} / {h4}"}
        if "tidy" in low and "10 iterations" in low:
            return "application:tidy-10x", label, {"section": f"{h3} / {h4}"}
        if "tidy" in low:
            return "application:tidy-single", label, {"section": f"{h3} / {h4}"}
        if "b8x" in low:
            return "application:b8x", label, {"section": f"{h3} / {h4}"}
        if "gopurs" in low and "50" in low:
            return "application:gopurs-50-pkgs", label, {"section": f"{h3} / {h4}"}
        if "phpurs" in low and "20" in low:
            return "application:phpurs-20-projects", label, {"section": f"{h3} / {h4}"}
        return None, label, {"section": f"{h3} / {h4}"}

    # 5. Rewrite benchmark results (ALL current and future `From ...` sections)
    if h3.startswith("Rewrite benchmark"):
        label = _strip_md(first_cell)
        rw_m = re.search(r"\((rewrites/([a-zA-Z0-9_-]+))\)", first_cell)
        if rw_m:
            rw_rel = rw_m.group(1)
            rw_name = rw_m.group(2)
            tid = f"rewrite:{rw_name}"
            if tid in TARGET_REGISTRY:
                return tid, label, {"rewrite": rw_name, "source": rw_rel, "section": f"{h3} / {h4}"}
            return None, f"{rw_name} ({label})", {"rewrite": rw_name, "source": rw_rel, "section": f"{h3} / {h4}"}
        return None, label, {"section": f"{h3} / {h4}"}

    return None, _strip_md(first_cell), {"section": f"{h3} / {h4}"}


def build_manifest(backend, readme_path=README_PATH, root=ROOT):
    """Build the complete README-driven manifest for one backend."""
    if backend not in ALL_BACKENDS:
        raise ValueError(f"Unknown backend '{backend}'. Expected one of: {', '.join(ALL_BACKENDS)}")

    core_labels = _load_core_case_labels(root)
    tables = parse_readme_tables(readme_path)

    targets = {}
    exclusions = {}
    unmapped = []
    extended_rows = []
    core_rows = []

    for tbl in tables:
        h3, h4, header, rows = tbl["h3"], tbl["h4"], tbl["header"], tbl["rows"]
        bk_cols = []
        for ci, hcell in enumerate(header):
            if backend in _backends_for_header_cell(hcell):
                bk_cols.append(ci)
        if not bk_cols:
            continue

        for cells in rows:
            if not _is_data_row(cells):
                continue
            measured = any(ci < len(cells) and _is_measured_cell(cells[ci]) for ci in bk_cols)
            if not measured:
                continue

            tid, label, meta = _resolve_row(h3, h4, cells[0], core_labels)
            if tid is None:
                unmapped.append({"label": label, "section": meta.get("section", ""), "source": meta.get("source", "")})
                continue

            if tid in EXPLICIT_EXCLUSIONS:
                ex = exclusions.setdefault(tid, {
                    "id": tid,
                    "reason": EXPLICIT_EXCLUSIONS[tid]["reason"],
                    "covered_by": EXPLICIT_EXCLUSIONS[tid]["covered_by"],
                    "readme_rows": [],
                })
                if label not in ex["readme_rows"]:
                    ex["readme_rows"].append(label)
                continue

            if tid not in TARGET_REGISTRY:
                unmapped.append({"label": label, "section": meta.get("section", ""), "target_id": tid})
                continue

            spec = targets.setdefault(tid, {
                "id": tid,
                **TARGET_REGISTRY[tid],
                "sections": [],
                "readme_rows": [],
            })
            sec = meta.get("section", "")
            if sec and sec not in spec["sections"]:
                spec["sections"].append(sec)
            if label not in spec["readme_rows"]:
                spec["readme_rows"].append(label)

            if tid == "extended:app-x" and label not in extended_rows:
                extended_rows.append(label)
            if tid.startswith("core:") and label not in core_rows:
                core_rows.append(label)

    # Deduplicate scaling:bend2 if scaling:3tier is already present (same ScalingBend2.purs module, superset)
    if "scaling:3tier" in targets and "scaling:bend2" in targets:
        for sec in targets["scaling:bend2"]["sections"]:
            if sec not in targets["scaling:3tier"]["sections"]:
                targets["scaling:3tier"]["sections"].append(sec)
        for row in targets["scaling:bend2"]["readme_rows"]:
            if row not in targets["scaling:3tier"]["readme_rows"]:
                targets["scaling:3tier"]["readme_rows"].append(row)
        del targets["scaling:bend2"]

    if "extended:app-x" in targets:
        targets["extended:app-x"]["measured_extended_items"] = extended_rows

    # Verify all target paths exist on disk
    missing_paths = []
    for tid, spec in targets.items():
        p = Path(root) / spec["path"]
        if not p.exists():
            missing_paths.append({"id": tid, "path": spec["path"]})

    # Order deterministically by category then ID
    cat_order = {"core": 0, "core-extra": 1, "extended": 2, "scaling": 3, "rewrites": 4}
    ordered_targets = sorted(targets.values(), key=lambda x: (cat_order.get(x["category"], 99), x["id"]))

    return {
        "schema": 1,
        "backend": backend,
        "readme": str(readme_path),
        "target_count": len(ordered_targets),
        "core_measured_rows": len(core_rows),
        "rewrite_count": sum(1 for t in ordered_targets if t["category"] == "rewrites"),
        "targets": ordered_targets,
        "exclusions": sorted(exclusions.values(), key=lambda x: x["id"]),
        "unmapped": unmapped,
        "missing_paths": missing_paths,
        "sync_ok": len(unmapped) == 0 and len(missing_paths) == 0,
    }


def assign_shards(targets, num_shards):
    """Deterministic greedy LPT weight-balanced sharding."""
    if num_shards <= 1:
        return [list(targets)]
    buckets = [[] for _ in range(num_shards)]
    loads = [0] * num_shards
    for t in sorted(targets, key=lambda x: (-int(x.get("weight", 1)), x["id"])):
        idx = min(range(num_shards), key=lambda i: (loads[i], i))
        buckets[idx].append(t)
        loads[idx] += int(t.get("weight", 1))
    for b in buckets:
        b.sort(key=lambda x: x["id"])
    return buckets


def main(argv=None):
    ap = argparse.ArgumentParser(description="Parse polypurs/README.md into a verified CI target manifest.")
    ap.add_argument("--backend", required=True, choices=ALL_BACKENDS + ["all"], help="Target backend or 'all'.")
    ap.add_argument("--readme", default=str(README_PATH), help="Path to polypurs/README.md.")
    ap.add_argument("--root", default=str(ROOT), help="Path to polypurs repository root.")
    ap.add_argument("--category", choices=["all", "core", "core-extra", "extended", "scaling", "rewrites"], default="all")
    ap.add_argument("--shards", type=int, default=1, help="Optional shard count preview.")
    ap.add_argument("--check-sync", action="store_true", help="Exit 1 if any measured README item is unmapped or missing.")
    ap.add_argument("--json", action="store_true", help="Output JSON manifest.")
    args = ap.parse_args(argv)

    backends = ALL_BACKENDS if args.backend == "all" else [args.backend]
    results = {}
    any_fail = False
    for bk in backends:
        m = build_manifest(bk, readme_path=Path(args.readme), root=Path(args.root))
        if args.category != "all":
            m["targets"] = [t for t in m["targets"] if t["category"] == args.category]
            m["target_count"] = len(m["targets"])
            m["rewrite_count"] = sum(1 for t in m["targets"] if t["category"] == "rewrites")
        if args.shards > 1:
            m["shard_plan"] = [
                {"shard": f"{i}/{args.shards}", "weight": sum(t["weight"] for t in b), "targets": [t["id"] for t in b]}
                for i, b in enumerate(assign_shards(m["targets"], args.shards))
            ]
        results[bk] = m
        if not m["sync_ok"]:
            any_fail = True

    if args.json:
        payload = results if args.backend == "all" else results[args.backend]
        print(json.dumps(payload, indent=2))
    else:
        for bk, m in results.items():
            cats = {}
            for t in m["targets"]:
                cats[t["category"]] = cats.get(t["category"], 0) + 1
            cat_str = ", ".join(f"{k}={v}" for k, v in sorted(cats.items()))
            status = "SYNC OK" if m["sync_ok"] else "SYNC FAIL"
            print(f"[{status}] {bk:9s}: targets={m['target_count']:2d} ({cat_str}) core_rows={m['core_measured_rows']} exclusions={len(m['exclusions'])}")
            for u in m["unmapped"]:
                print(f"  UNMAPPED: {u}", file=sys.stderr)
            for mp in m["missing_paths"]:
                print(f"  MISSING PATH: {mp}", file=sys.stderr)
            if args.shards > 1:
                for sp in m["shard_plan"]:
                    print(f"    shard {sp['shard']} (w={sp['weight']}): {', '.join(sp['targets'])}")

    if args.check_sync and any_fail:
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
