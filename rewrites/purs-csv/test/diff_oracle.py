#!/usr/bin/env python3
"""Independent 3-way differential oracle comparing purs-csv against:
  1. Python stdlib C `_csv` module (whose forgiving DFA BurntSushi rust-csv mirrors)
  2. Go stdlib `encoding/csv` (strict RFC 4180 oracle)
"""

import csv
import io
import json
import os
import random
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
GO_ORACLE = os.path.join(ROOT, "build", "go_oracle")


def run_purs(path: str, mode: str) -> tuple[int, str]:
    proc = subprocess.run(
        [
            "node",
            "-e",
            "import('./output/Main/index.js').then(m => m.main())",
            "dump-json",
            path,
            mode,
        ],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    return proc.returncode, proc.stdout.strip()


def run_go(path: str, mode: str) -> tuple[int, str]:
    proc = subprocess.run(
        [GO_ORACLE, mode, path],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    return proc.returncode, proc.stdout.strip()


def parse_python_csv(raw_text: str, delimiter: str = ",", skip_blank: bool = True) -> list[list[str]]:
    # Python csv.reader skips blank lines as [] whereas rust-csv skips blank lines completely.
    rdr = csv.reader(io.StringIO(raw_text, newline=""), delimiter=delimiter, doublequote=True)
    rows = []
    for row in rdr:
        if skip_blank and len(row) == 0:
            continue
        rows.append(row)
    return rows


def test_fixtures() -> int:
    passed = 0
    f1 = os.path.join(ROOT, "fixtures", "rfc4180_complex.csv")
    with open(f1, "r", encoding="utf-8", newline="") as fh:
        raw1 = fh.read()
    py_rows = parse_python_csv(raw1)
    rc_p, out_p = run_purs(f1, "strict")
    assert rc_p == 0, f"purs failed on {f1}: {out_p}"
    purs_rows = json.loads(out_p)
    assert purs_rows == py_rows, f"purs vs python mismatch on {f1}:\n  purs={purs_rows}\n  py={py_rows}"
    passed += 1

    rc_pn, out_pn = run_purs(f1, "strict-norm")
    rc_g, out_g = run_go(f1, "strict")
    assert rc_pn == 0 and rc_g == 0, f"strict-norm vs go failed: purs={out_pn}, go={out_g}"
    assert json.loads(out_pn) == json.loads(out_g), f"purs vs go mismatch on {f1}"
    passed += 1

    # Semicolon + comments fixture (verify exact equality between purs-csv and Go encoding/csv)
    f2 = os.path.join(ROOT, "fixtures", "semi_comments.csv")
    rc_p2, out_p2 = run_purs(f2, "semi-comment-norm")
    rc_g2, out_g2 = run_go(f2, "semi-comment")
    assert rc_p2 == 0, f"purs semi-comment-norm failed: {out_p2}"
    assert rc_g2 == 0, f"go semi-comment failed: {out_g2}"
    purs_rows2 = json.loads(out_p2)
    go_rows2 = json.loads(out_g2)
    assert len(go_rows2) == 5, f"expected 5 non-comment rows in semi_comments.csv, got {len(go_rows2)}"
    assert purs_rows2 == go_rows2, f"purs vs go mismatch on {f2}:\n  purs={purs_rows2}\n  go={go_rows2}"
    passed += 1
    return passed


def gen_rfc4180_csv(rng: random.Random) -> tuple[str, list[list[str]]]:
    alphabet = [
        "a", "b", "x", "0", "9", ",", "\"", " ", "\t",
        "\n", "\r\n", "é", "€", "日", "😀", "hello", "123.45",
    ]
    n_rows = rng.randint(1, 12)
    n_cols = rng.randint(1, 6)
    rows = []
    for _ in range(n_rows):
        row = []
        for _ in range(n_cols):
            k = rng.randint(0, 5)
            field = "".join(rng.choice(alphabet) for _ in range(k))
            row.append(field)
        rows.append(row)
    # Single empty field row must be quoted as "" so blank lines aren't ambiguous
    eol = rng.choice(["\n", "\r\n"])
    lines = []
    for row in rows:
        encoded = []
        for fi, field in enumerate(row):
            need_q = (
                (len(row) == 1 and field == "")
                or any(ch in field for ch in (",", "\"", "\n", "\r"))
                or rng.random() < 0.25
            )
            if need_q:
                encoded.append("\"" + field.replace("\"", "\"\"") + "\"")
            else:
                encoded.append(field)
        lines.append(",".join(encoded))
    text = eol.join(lines) + (eol if rng.random() < 0.7 else "")
    return text, rows


def test_random_strict_3way(tmpdir: str, count: int = 100) -> int:
    rng = random.Random(20261225)
    for i in range(count):
        text, expected = gen_rfc4180_csv(rng)
        path = os.path.join(tmpdir, f"strict_{i}.csv")
        with open(path, "w", encoding="utf-8", newline="") as fh:
            fh.write(text)
        py_rows = parse_python_csv(text)
        rc_p, out_p = run_purs(path, "strict")
        assert rc_p == 0, f"purs strict failed on case {i}: {out_p} text={text!r}"
        purs_rows = json.loads(out_p)
        assert purs_rows == expected, f"purs vs generator mismatch case {i}"
        assert purs_rows == py_rows, f"purs vs python mismatch case {i}:\n  purs={purs_rows}\n  py={py_rows}"

        # Compare normalized quoted newlines against Go stdlib encoding/csv
        rc_pn, out_pn = run_purs(path, "strict-norm")
        rc_g, out_g = run_go(path, "strict")
        assert rc_pn == 0 and rc_g == 0, f"strict-norm vs go failed on case {i}"
        assert json.loads(out_pn) == json.loads(out_g), (
            f"purs strict-norm vs go mismatch case {i}:\n  purs={out_pn}\n  go={out_g}"
        )
    return count


def test_forgiving_vs_python(tmpdir: str) -> int:
    # BurntSushi rust-csv forgiving behavior mirrors Python C _csv on malformed quotes
    cases = [
        'a"b,c"d\n',
        'foo"bar"baz\n',
        '"a"b,c\n',
        '"a"b"c,d\n',
        '"a" ,b\n',
        ' "a",b\n',
        '""x,y\n',
        'a,"b"c"d,e\n',
        'a,b\n"x"y,z"w\n',
        '"hello""world"tail,ok\n',
        '1,2,3\n4,5\n6\n',
        ',,\n,,\n',
        'a,\nb,\n',
        ',a\n,b\n',
        'café"x,"😀"y\n',
        '"a\nb"c,d\n',
        'a"b"c"d,e"f\n',
        '"""",""""""\n',
        '   ,  \t  \n',
        'a,b\n\n\nc,d\n',
    ]
    rng = random.Random(998877)
    tokens = ["a", "b", ",", "\"", " ", "x", "é", "\n"]
    for _ in range(30):
        # Generate random lines with valid/malformed quotes (always closed or EOF-safe without bare CR)
        lines = []
        for _ in range(rng.randint(1, 4)):
            s = "".join(rng.choice(tokens[:-1]) for _ in range(rng.randint(1, 12)))
            # Keep quote parity even so Python _csv doesn't raise EOF error on unclosed quote
            if s.count("\"") % 2 == 1:
                s += "\""
            lines.append(s)
        cases.append("\n".join(lines) + "\n")

    for i, text in enumerate(cases):
        path = os.path.join(tmpdir, f"forgiving_{i}.csv")
        with open(path, "w", encoding="utf-8", newline="") as fh:
            fh.write(text)
        py_rows = parse_python_csv(text)
        rc_p, out_p = run_purs(path, "flex")
        assert rc_p == 0, f"purs flex failed on forgiving case {i}: {out_p} text={text!r}"
        purs_rows = json.loads(out_p)
        assert purs_rows == py_rows, (
            f"forgiving mismatch case {i} text={text!r}:\n  purs={purs_rows}\n  py={py_rows}"
        )
    return len(cases)


def test_strict_rejections_vs_go(tmpdir: str) -> int:
    bad_cases = [
        'a"b,c\n',
        '"a"b,c\n',
        '"a" ,b\n',
        ' "a",b\n',
        '"unclosed\n',
        'a,b\n"unclosed,field',
        'a,b,c\n1,2\n',
        'a,b\n1,2,3\n',
        'a,b\n1,2\n3\n',
        'foo"bar\n',
        '"ok","bad"x\n',
        'x,"a""b"c\n',
        '1,2\n3,4,5\n',
        'a,"b\nc"d\n',
        '"""\n',
    ]
    for i, text in enumerate(bad_cases):
        path = os.path.join(tmpdir, f"bad_{i}.csv")
        with open(path, "w", encoding="utf-8", newline="") as fh:
            fh.write(text)
        rc_p, out_p = run_purs(path, "strict")
        rc_g, out_g = run_go(path, "strict")
        assert rc_p != 0, f"purs strict ACCEPTED bad case {i} {text!r}: {out_p}"
        assert rc_g != 0, f"go strict ACCEPTED bad case {i} {text!r}: {out_g}"
    return len(bad_cases)


def test_cli_adversarial(tmpdir: str) -> int:
    passed = 0

    # 1. Control chars 0x00..0x1F must emit valid RFC 8259 JSON matching Python _csv
    ctrl_path = os.path.join(tmpdir, "ctrl_chars.csv")
    ctrl_text = "a\x01b,c\x1fb,\"d\x02\x07\x08\x0b\x0c\x0e\x1e\x1fe\"\n"
    with open(ctrl_path, "wb") as fh:
        fh.write(ctrl_text.encode("utf-8"))
    rc_c, out_c = run_purs(ctrl_path, "flex")
    assert rc_c == 0, f"purs dump-json failed on control chars: {out_c}"
    purs_ctrl = json.loads(out_c)
    py_ctrl = parse_python_csv(ctrl_text)
    assert purs_ctrl == py_ctrl, f"control char JSON mismatch: purs={purs_ctrl!r} py={py_ctrl!r}"
    passed += 1

    # 2. Raw non-UTF8 bytes: dump-json must fail with Utf8Error (never silent U+FFFD)
    bad_utf8_path = os.path.join(tmpdir, "non_utf8.csv")
    with open(bad_utf8_path, "wb") as fh:
        fh.write(b"a,\xff\xfe\n")
    rc_u, out_u = run_purs(bad_utf8_path, "flex")
    assert rc_u != 0 and "invalid UTF-8" in out_u, f"dump-json accepted invalid UTF-8: rc={rc_u} out={out_u!r}"
    passed += 1

    # 3. Raw non-UTF8 bytes: `parse` preserves exact 5 raw bytes without U+FFFD corruption
    proc_p = subprocess.run(
        [
            "node",
            "-e",
            "import('./output/Main/index.js').then(m => m.main())",
            "parse",
            bad_utf8_path,
            "flex",
        ],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    assert proc_p.returncode == 0, f"parse failed on raw binary CSV: {proc_p.stdout}"
    assert "bytes=5 " in proc_p.stdout and "digest=eb5c2377" in proc_p.stdout, (
        f"raw binary CSV corrupted: {proc_p.stdout!r}"
    )
    passed += 1

    # 4. Unknown subcommand must exit 2 with Usage
    proc_u = subprocess.run(
        [
            "node",
            "-e",
            "import('./output/Main/index.js').then(m => m.main())",
            "unknown-subcmd",
        ],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    assert proc_u.returncode == 2 and proc_u.stdout.startswith("Usage:"), (
        f"unknown subcommand failed: rc={proc_u.returncode} out={proc_u.stdout!r}"
    )
    passed += 1
    return passed


def main() -> None:
    if not os.path.exists(GO_ORACLE):
        print(f"Building Go oracle -> {GO_ORACLE}")
        env = os.environ.copy()
        env["GOMAXPROCS"] = "2"
        subprocess.run(
            ["go", "build", "-o", GO_ORACLE, "."],
            cwd=os.path.join(ROOT, "test", "go_oracle"),
            env=env,
            check=True,
        )

    n_fix = test_fixtures()
    with tempfile.TemporaryDirectory(prefix="purs_csv_diff_") as tmpdir:
        n_strict = test_random_strict_3way(tmpdir, 100)
        n_forg = test_forgiving_vs_python(tmpdir)
        n_bad = test_strict_rejections_vs_go(tmpdir)
        n_cli = test_cli_adversarial(tmpdir)

    total = n_fix + n_strict + n_forg + n_bad + n_cli
    print(
        f"DIFFERENTIAL ORACLE OK: {total}/{total} passed "
        f"(fixtures={n_fix}, strict_3way={n_strict}, forgiving_vs_python={n_forg}, "
        f"strict_reject_vs_go={n_bad}, cli_adversarial={n_cli})"
    )


if __name__ == "__main__":
    main()
