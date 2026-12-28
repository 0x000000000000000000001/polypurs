#!/usr/bin/env python3
"""
Fast single-process TOML v1.0.0 conformance runner for purs-toml backends.

Uses the official toml-lang/toml-test v1.0.0 test corpus (test/toml-test/)
and implements the exact tagged-JSON semantic comparison from toml-test/json.go.
"""

import argparse
from datetime import date, datetime, time as dt_time, timezone
import hashlib
import json
import math
import os
from pathlib import Path
import subprocess
import sys
import tempfile

try:
    import tomllib  # Python 3.11+ stdlib independent TOML v1.0.0 parser
except ImportError:
    tomllib = None


def load_test_lists(suite_dir: Path):
    manifest_file = suite_dir / "files-toml-1.0.0"
    entries = [
        line.strip()
        for line in manifest_file.read_text(encoding="utf-8").splitlines()
        if line.strip()
    ]
    valid = sorted(e for e in entries if e.startswith("valid/") and e.endswith(".toml"))
    invalid = sorted(e for e in entries if e.startswith("invalid/") and e.endswith(".toml"))
    return valid, invalid


def is_tagged_value(obj):
    return isinstance(obj, dict) and set(obj.keys()) == {"type", "value"}


def parse_rfc3339_datetime(val: str) -> datetime:
    s = val.replace(" ", "T").replace("t", "T").replace("z", "Z")
    if s.endswith("Z"):
        s = s[:-1] + "+00:00"
    # Python 3.9/3.12 fromisoformat handles up to 6 fractional digits; truncate >6 if present
    # while keeping exact nanosecond comparison separately.
    return datetime.fromisoformat(s)


def split_time_frac(val: str):
    """Return (base_without_frac, nanos_int, suffix) for RFC 3339 time strings."""
    s = val.replace(" ", "T").replace("t", "T").replace("z", "Z")
    # Locate timezone suffix if any (after T or after time)
    tz_pos = -1
    t_pos = s.find("T")
    search_start = t_pos + 1 if t_pos >= 0 else 0
    for idx in range(search_start, len(s)):
        if s[idx] in ("Z", "+", "-"):
            tz_pos = idx
            break
    tz_part = s[tz_pos:] if tz_pos >= 0 else ""
    main = s[:tz_pos] if tz_pos >= 0 else s
    if "." in main:
        base, frac = main.split(".", 1)
        frac_pad = (frac[:9]).ljust(9, "0")
        nanos = int(frac_pad)
    else:
        base = main
        nanos = 0
    return base, nanos, tz_part


def compare_datetimes(kind: str, want: str, have: str, microsecond_precision: bool = False):
    if kind == "date-local":
        return want == have
    if kind == "time-local":
        wb, wn, _ = split_time_frac(want)
        hb, hn, _ = split_time_frac(have)
        if microsecond_precision:
            return wb == hb and (wn // 1000) == (hn // 1000)
        return wb == hb and wn == hn
    if kind == "datetime-local":
        wb, wn, _ = split_time_frac(want)
        hb, hn, _ = split_time_frac(have)
        if microsecond_precision:
            return wb == hb and (wn // 1000) == (hn // 1000)
        return wb == hb and wn == hn
    if kind == "datetime":
        wb, wn, wtz = split_time_frac(want)
        hb, hn, htz = split_time_frac(have)
        wt = parse_rfc3339_datetime(wb + (wtz or "Z")).astimezone(timezone.utc)
        ht = parse_rfc3339_datetime(hb + (htz or "Z")).astimezone(timezone.utc)
        if microsecond_precision:
            return wt == ht and (wn // 1000) == (hn // 1000)
        return wt == ht and wn == hn
    return want == have


def compare_floats(want: str, have: str):
    wl = want.lower()
    hl = have.lower()
    if wl.endswith("nan") or hl.endswith("nan"):
        return wl.lstrip("+-") == hl.lstrip("+-")
    wf = float(wl)
    hf = float(hl)
    if math.isnan(wf) and math.isnan(hf):
        return True
    if wf == 0.0 and hf == 0.0:
        return math.copysign(1.0, wf) == math.copysign(1.0, hf)
    return wf == hf


def py_to_tagged(obj):
    """Convert Python tomllib.loads output into toml-test tagged JSON structure."""
    if isinstance(obj, dict):
        return {k: py_to_tagged(v) for k, v in obj.items()}
    if isinstance(obj, list):
        return [py_to_tagged(x) for x in obj]
    if isinstance(obj, bool):
        return {"type": "bool", "value": "true" if obj else "false"}
    if isinstance(obj, int):
        return {"type": "integer", "value": str(obj)}
    if isinstance(obj, float):
        if math.isnan(obj):
            return {"type": "float", "value": "nan"}
        if math.isinf(obj):
            return {"type": "float", "value": "-inf" if obj < 0 else "inf"}
        if obj == 0.0:
            return {"type": "float", "value": "-0.0" if math.copysign(1.0, obj) < 0 else "0.0"}
        return {"type": "float", "value": repr(obj)}
    if isinstance(obj, str):
        return {"type": "string", "value": obj}
    if isinstance(obj, datetime):
        kind = "datetime" if obj.tzinfo is not None else "datetime-local"
        return {"type": kind, "value": obj.isoformat()}
    if isinstance(obj, date):
        return {"type": "date-local", "value": obj.isoformat()}
    if isinstance(obj, dt_time):
        return {"type": "time-local", "value": obj.isoformat()}
    raise TypeError(f"Unsupported tomllib value type: {type(obj)!r}")


def compare_json(want, have, path="", microsecond_precision: bool = False):
    if isinstance(want, dict):
        if not isinstance(have, dict):
            return f"{path}: expected dict, got {type(have).__name__}"
        w_val = is_tagged_value(want)
        h_val = is_tagged_value(have)
        if w_val != h_val:
            return f"{path}: table vs value mismatch (want={want}, have={have})"
        if w_val and h_val:
            wt = want["type"]
            ht = have["type"]
            if wt != ht:
                return f"{path}: type mismatch want={wt} have={ht}"
            wv = want["value"]
            hv = have["value"]
            if wt == "float":
                if not compare_floats(wv, hv):
                    return f"{path}: float mismatch want={wv} have={hv}"
                return None
            if wt in ("datetime", "datetime-local", "date-local", "time-local"):
                if not compare_datetimes(wt, wv, hv, microsecond_precision=microsecond_precision):
                    return f"{path}: {wt} mismatch want={wv} have={hv}"
                return None
            if wt == "bool":
                if wv.lower() != hv.lower():
                    return f"{path}: bool mismatch want={wv} have={hv}"
                return None
            if wv != hv:
                return f"{path}: {wt} mismatch want={wv!r} have={hv!r}"
            return None
        w_keys = set(want.keys())
        h_keys = set(have.keys())
        if w_keys != h_keys:
            missing = sorted(w_keys - h_keys)
            extra = sorted(h_keys - w_keys)
            return f"{path}: key mismatch missing={missing} extra={extra}"
        for k in sorted(w_keys):
            sub_path = f"{path}.{k}" if path else k
            err = compare_json(want[k], have[k], sub_path, microsecond_precision=microsecond_precision)
            if err:
                return err
        return None
    if isinstance(want, list):
        if not isinstance(have, list):
            return f"{path}: expected list, got {type(have).__name__}"
        if len(want) != len(have):
            return f"{path}: array length mismatch want={len(want)} have={len(have)}"
        for i, (we, he) in enumerate(zip(want, have)):
            err = compare_json(we, he, f"{path}[{i}]", microsecond_precision=microsecond_precision)
            if err:
                return err
        return None
    if want != have:
        return f"{path}: mismatch want={want!r} have={have!r}"
    return None


def run_batch(cmd_prefix, subcommand, paths):
    with tempfile.NamedTemporaryFile("w", encoding="utf-8", delete=False) as tf:
        for p in paths:
            tf.write(str(p) + "\n")
        manifest_path = tf.name
    try:
        proc = subprocess.run(
            cmd_prefix + [subcommand, manifest_path],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            encoding="utf-8",
            check=False,
        )
        if proc.returncode != 0:
            raise RuntimeError(
                f"Batch command failed (exit {proc.returncode}): {proc.stderr.strip()}"
            )
        return proc.stdout
    finally:
        try:
            os.unlink(manifest_path)
        except OSError:
            pass


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--suite",
        type=Path,
        default=Path(__file__).resolve().parent / "toml-test",
        help="Path to toml-test v1.0.0 directory",
    )
    parser.add_argument(
        "--dump",
        type=Path,
        help="Write raw batch outputs here for exact cross-backend parity checks",
    )
    parser.add_argument(
        "--max-failures",
        type=int,
        default=30,
        help="Maximum individual failure lines to print per category",
    )
    parser.add_argument(
        "--no-tomllib",
        action="store_true",
        help="Skip independent Python 3.11+ tomllib verification of encoded TOML outputs",
    )
    parser.add_argument(
        "--require-tomllib",
        action="store_true",
        help="Fail if Python stdlib tomllib is unavailable",
    )
    parser.add_argument(
        "cmd",
        nargs=argparse.REMAINDER,
        help="Command prefix to execute purs-toml (after --)",
    )
    args = parser.parse_args()
    cmd = list(args.cmd)
    if cmd and cmd[0] == "--":
        cmd = cmd[1:]
    if not cmd:
        parser.error("Provide command prefix after --")

    if args.require_tomllib and tomllib is None:
        print("ERROR: --require-tomllib requested but Python tomllib is unavailable (need Python 3.11+)", file=sys.stderr)
        sys.exit(2)
    use_tomllib = (tomllib is not None) and (not args.no_tomllib)

    valid_rel, invalid_rel = load_test_lists(args.suite)
    all_decode_paths = [args.suite / r for r in (valid_rel + invalid_rel)]
    valid_json_paths = [args.suite / r.replace(".toml", ".json") for r in valid_rel]

    decode_stdout = run_batch(cmd, "batch-decode", all_decode_paths)
    encode_stdout = run_batch(cmd, "batch-encode", valid_json_paths)

    dump_payload = "=== DECODE ===\n" + decode_stdout + "\n=== ENCODE ===\n" + encode_stdout
    if args.dump:
        args.dump.parent.mkdir(parents=True, exist_ok=True)
        args.dump.write_text(dump_payload, encoding="utf-8")

    decode_map = {}
    for line in decode_stdout.splitlines():
        parts = line.split("\t", 2)
        if len(parts) >= 2:
            decode_map[parts[1]] = (parts[0], parts[2] if len(parts) > 2 else "")

    encode_map = {}
    for line in encode_stdout.splitlines():
        parts = line.split("\t", 3)
        if len(parts) >= 2:
            encode_map[parts[1]] = (
                parts[0],
                parts[2] if len(parts) > 2 else "",
                parts[3] if len(parts) > 3 else "",
            )

    valid_pass = 0
    valid_fails = []
    for rel in valid_rel:
        p = str(args.suite / rel)
        jp = args.suite / rel.replace(".toml", ".json")
        want = json.loads(jp.read_text(encoding="utf-8"))
        status, payload = decode_map.get(p, ("MISSING", ""))
        if status != "OK":
            valid_fails.append(f"  FAIL {rel}: decoder returned {status}")
            continue
        try:
            have = json.loads(payload)
        except json.JSONDecodeError as exc:
            valid_fails.append(f"  FAIL {rel}: invalid JSON output ({exc})")
            continue
        err = compare_json(want, have)
        if err:
            valid_fails.append(f"  FAIL {rel}: {err}")
        else:
            valid_pass += 1

    invalid_pass = 0
    invalid_fails = []
    for rel in invalid_rel:
        p = str(args.suite / rel)
        status, _ = decode_map.get(p, ("MISSING", ""))
        if status == "ERR":
            invalid_pass += 1
        else:
            invalid_fails.append(f"  FAIL {rel}: expected ERR, got {status}")

    encode_pass = 0
    encode_fails = []
    tomllib_pass = 0
    tomllib_fails = []
    for rel in valid_rel:
        jp = args.suite / rel.replace(".toml", ".json")
        want = json.loads(jp.read_text(encoding="utf-8"))
        status, payload, raw_toml_json = encode_map.get(str(jp), ("MISSING", "", ""))
        if status != "OK":
            encode_fails.append(f"  FAIL {rel}: encoder returned {status} {payload}")
            continue
        try:
            have = json.loads(payload)
        except json.JSONDecodeError as exc:
            encode_fails.append(f"  FAIL {rel}: invalid JSON after roundtrip ({exc})")
            continue
        err = compare_json(want, have)
        if err:
            encode_fails.append(f"  FAIL {rel}: {err}")
            continue

        if use_tomllib:
            if not raw_toml_json:
                tomllib_fails.append(f"  FAIL {rel}: missing raw TOML payload for tomllib check")
                encode_fails.append(f"  FAIL {rel}: missing raw TOML payload for tomllib check")
                continue
            try:
                raw_toml = json.loads(raw_toml_json)
                parsed = tomllib.loads(raw_toml)
                indep = py_to_tagged(parsed)
            except Exception as exc:
                msg = f"  FAIL {rel}: tomllib rejected encoded TOML ({exc})"
                tomllib_fails.append(msg)
                encode_fails.append(msg)
                continue
            indep_err = compare_json(want, indep, microsecond_precision=True)
            if indep_err:
                msg = f"  FAIL {rel}: tomllib semantic mismatch ({indep_err})"
                tomllib_fails.append(msg)
                encode_fails.append(msg)
                continue
            tomllib_pass += 1

        encode_pass += 1

    digest = hashlib.sha256(dump_payload.encode("utf-8")).hexdigest()[:16]
    total_pass = valid_pass + invalid_pass + encode_pass
    total_all = len(valid_rel) + len(invalid_rel) + len(valid_rel)

    print(f"valid decoder : {valid_pass:3d} / {len(valid_rel):3d} passed ({len(valid_fails)} failed)")
    print(f"invalid tests : {invalid_pass:3d} / {len(invalid_rel):3d} passed ({len(invalid_fails)} failed)")
    if use_tomllib:
        print(f"encoder tests : {encode_pass:3d} / {len(valid_rel):3d} passed ({len(encode_fails)} failed; tomllib independent: {tomllib_pass}/{len(valid_rel)})")
    else:
        print(f"encoder tests : {encode_pass:3d} / {len(valid_rel):3d} passed ({len(encode_fails)} failed; tomllib unavailable on Python < 3.11)")
    print(f"TOTAL         : {total_pass:3d} / {total_all:3d} passed | output_sha256_prefix={digest}")

    for label, fails in [
        ("VALID FAILURES", valid_fails),
        ("INVALID FAILURES", invalid_fails),
        ("ENCODER FAILURES", encode_fails),
    ]:
        if fails:
            print(f"\n{label} ({len(fails)}):")
            for line in fails[: args.max_failures]:
                print(line)
            if len(fails) > args.max_failures:
                print(f"  ... and {len(fails) - args.max_failures} more")

    sys.exit(0 if total_pass == total_all else 1)


if __name__ == "__main__":
    main()
