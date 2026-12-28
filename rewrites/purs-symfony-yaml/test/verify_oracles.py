#!/usr/bin/env python3
"""Differential oracle verifier for purs-symfony-yaml.

Runs 85+ YAML 1.2 / Symfony YAML fixtures through:
  1. Target CLI (purs-symfony-yaml under any backend: purs JS, purjs, gopurs, purust, phpurs, pypurs)
  2. Ruby Psych / LibYAML 0.2.1 (C reference YAML parser, verifying shared YAML 1.1/1.2 subset)
  3. yamljs (JavaScript port of Symfony YAML, verifying Symfony YAML subset)

Also dumps deterministic output when --dump <path> is given for cross-backend SHA-256 parity.
"""

import argparse
import json
import math
import subprocess
import sys
import tempfile
from pathlib import Path

# Each fixture: (name, yaml_text, mode, check_ruby, check_yamljs)
# mode: "single" | "multi" | "error"
ORACLE_CASES = [
    # --- Block collections ---
    ("seq_simple", "- apple\n- banana\n- carrot\n", "single", True, True),
    ("seq_nested", "-\n  - foo\n  - bar\n  - baz\n", "single", True, True),
    ("seq_compact_nested", "- - a\n  - b\n- - c\n", "single", True, False),
    ("seq_mixed", "- apple\n-\n  - foo\n  - bar\n  - 123\n- banana\n", "single", True, True),
    ("seq_empty_items", "-\n-\n- end\n", "single", True, False),
    ("map_simple", "foo: whatever\nbar: stuff\n", "single", True, True),
    ("map_nested", "foo: whatever\nbar:\n  fruit: apple\n  name: steve\n  sport: baseball\n", "single", True, True),
    ("map_indentless_seq", "allow:\n- 'localhost'\n- '%.example.org'\nnext: 1\n", "single", True, True),
    ("map_in_seq_compact", "- name: Alice\n  roles:\n    - admin\n    - ops\n- name: Bob\n  roles: [viewer]\n", "single", True, True),
    ("map_whole_doc_indented", "---\n  foo: \"bar\"\n  baz:\n    - \"qux\"\n    - \"quxx\"\n  corge: null\n", "single", True, True),
    ("map_quoted_keys", "\"a:b\": 1\n'c d': 2\n\"\": empty\n", "single", True, False),
    ("map_int_keys", "1: one\n2: two\n3: three\n", "single", True, False),
    ("map_complex_key", "? [a, b]\n: pair\n", "single", True, False),
    ("map_comments_less_indented", "parts:\n    a: 'b'\n    # normal comment\n    c: 'd'\n# less indented comment\n    e: 'f'\n", "single", True, True),
    ("seq_comments_less_indented", "list:\n  - item1\n#  - item2\n  - item3\n  # - item4\n", "single", True, True),
    ("plain_colons_and_hashes", "url: https://example.com:8443/a:b\ntag: foo#bar # comment\nempty: # only comment\n", "single", True, False),
    ("plain_multiline_in_map", "desc: hello\n  world\n\n  paragraph two\nnext: 42\n", "single", True, False),
    ("plain_brackets_in_block", "expr: arr[0], obj{k}\n", "single", True, False),
    ("bom_crlf", "\ufeffa: 1\r\nb: 2\r\nc: 3\r\n", "single", False, False),  # LibYAML 0.2.1 has BOM+CRLF truncation bug
    ("unicode_utf8_emoji", "fr: café\njp: 東京\nrocket: 🚀\n", "single", True, True),

    # --- Flow collections ---
    ("flow_empty_seq", "[]\n", "single", True, True),
    ("flow_empty_map", "{}\n", "single", True, True),
    ("flow_seq", "[1, 2, 3, true, null]\n", "single", True, True),
    ("flow_seq_trailing_comma", "[1, 2, ]\n", "single", True, False),
    ("flow_map", "{name: Steve, foo: bar, n: 42}\n", "single", True, True),
    ("flow_map_trailing_comma", "{a: 1, b: 2,}\n", "single", True, False),
    ("flow_map_nested", "{val1: \"string\", val2: {v2k1: \"v2k1v\", nums: [1, 2]}}\n", "single", True, True),
    ("flow_json_no_space", "{\"a\":1,\"b\":[2,3],\"c\":{\"d\":true,\"e\":null}}\n", "single", True, False),
    ("flow_implicit_nulls", "{a:, b}\n", "single", False, False),  # YAML 1.2 §7.4.2; LibYAML 0.2.1 is YAML 1.1
    ("flow_implicit_nulls_spaced", "{a: , b}\n", "single", True, False),
    ("flow_explicit_empty_key", "{ ? }\n", "single", True, False),
    ("flow_explicit_empty_key_comma", "{ ? , a: 1 }\n", "single", True, False),
    ("flow_explicit_multiline_key", "{? a\nb : 1}\n", "single", True, False),
    ("flow_compact_pair_in_seq", "[a: 1, b: 2, plain]\n", "single", True, False),
    ("flow_multiline_comments", "[\n  1, # first\n  2, # second\n  {x: 10,\n   y: 20}\n]\n", "single", True, False),
    ("flow_multiline_plain", "[\n  hello\n  world\n\n  again\n]\n", "single", True, False),
    ("flow_tabs", "[\t1,\t2,\n\t3\t]\n", "single", True, False),

    # --- Quoted strings & escapes ---
    ("quote_double_empty", "\"\"\n", "single", True, True),
    ("quote_single_empty", "''\n", "single", True, True),
    ("quote_single_apostrophe", "'it''s a ''test'''\n", "single", True, True),
    ("quote_single_backslash", "'a\\nb\\tc\\\\d'\n", "single", True, True),
    ("quote_double_escapes", "\"a\\nb\\tc\\rd\\\\e\\\"f\\/g\"\n", "single", True, True),
    ("quote_double_control", "\"\\0\\a\\b\\v\\f\\e\\ \"\n", "single", True, False),
    ("quote_double_yaml12_ws", "\"\\N\\_\\L\\P\"\n", "single", True, False),
    ("quote_double_hex", "\"\\x48\\x69\\x21\"\n", "single", True, False),
    ("quote_double_unicode", "\"caf\\u00e9 \\u2603 \\U0001F680\"\n", "single", True, False),
    ("quote_double_line_cont", "\"hello \\\n    world\"\n", "single", True, False),
    ("quote_double_esc_nl_blank", "\"hello \\\n\n  world\"\n", "single", True, False),
    ("quote_double_esc_nl_2blank", "\"hello \\\n\n\n  world\"\n", "single", True, False),
    ("quote_double_multiline", "\"line one\n  line two\n\n  line three\"\n", "single", True, False),
    ("quote_double_esc_space_nl", "\"hello\\ \n  world\"\n", "single", True, False),
    ("quote_single_multiline", "'first\n  second\n\n  third\n\n\n  fourth'\n", "single", True, False),
    ("quote_keywords_str", "[\"null\", \"true\", \"false\", \"123\", \"2026-12-25\"]\n", "single", True, True),

    # --- Block scalars (| and >) ---
    ("bscalar_literal_clip", "this: |\n  Foo\n  Bar\n", "single", True, True),
    ("bscalar_literal_strip", "this: |-\n  Foo\n  Bar\n\n", "single", True, True),
    ("bscalar_literal_keep", "this: |+\n  Foo\n  Bar\n\n\n", "single", True, True),
    ("bscalar_literal_three_modes", "clipped: |\n  One.\n\n\n\nstripped: |-\n  Zero.\n\n\n\nkept: |+\n  Four.\n\n\n\nend: ok\n", "single", True, True),
    ("bscalar_folded_clip", "q: >\n  hello\n  world\n\n  next\n", "single", True, True),
    ("bscalar_folded_strip", "q: >-\n  hello\n  world\n\n", "single", True, True),
    ("bscalar_folded_keep", "q: >+\n  hello\n  world\n\n\n", "single", True, True),
    ("bscalar_folded_two_empty", ">\n  a\n\n\n  b\n", "single", True, False),
    ("bscalar_folded_more_indented", ">\n  a\n\n    b\n    c\n\n  d\n", "single", True, False),
    ("bscalar_folded_more_ind_adj", ">\n  a\n    b\n  c\n", "single", True, False),
    ("bscalar_folded_all_space_more", ">\n  a\n   \n  b\n", "single", True, False),
    ("bscalar_explicit_indent_root", "|2\n   lead\n  norm\n", "single", True, False),
    ("bscalar_explicit_indent_nested", "a:\n  b: |2\n    x\n     y\n", "single", True, False),
    ("bscalar_explicit_indent_both_orders", "a: |-2\n   x\n  y\nb: |2-\n   x\n  y\n", "single", True, False),
    ("bscalar_leading_empty_lit", "|\n\n  a\n  b\n", "single", True, False),
    ("bscalar_leading_empty_fold", ">\n\n  a\n  b\n", "single", True, False),
    ("bscalar_empty_clip", "|\n\n\n", "single", True, False),
    ("bscalar_empty_strip", "|-\n\n\n", "single", True, False),
    ("bscalar_empty_keep", "|+\n\n\n", "single", True, False),
    ("bscalar_in_seq", "- |\n  hello\n  world\n- >-\n  foo\n  bar\n- end\n", "single", True, False),
    ("bscalar_doc_markers_inside", "foo: |\n  ---\n  foo: bar\n  ---\n  yo: baz\nbar: |\n  ok\n", "single", True, True),
    ("bscalar_header_comment", "a: | # header comment\n  hello\nb: 1\n", "single", True, False),
    ("bscalar_eof_no_nl_clip", "|\n  hello", "single", True, False),
    ("bscalar_eof_no_nl_keep", "|+\n  hello", "single", True, False),
    ("bscalar_eof_no_nl_keep_empty", "|+\n  ", "single", True, False),
    ("bscalar_eof_no_nl_folded_clip", ">\n  hello", "single", True, False),

    # --- Anchors, aliases, merge keys ---
    ("anchor_scalar", "- &showell Steve\n- Clark\n- *showell\n", "single", True, True),
    ("anchor_map_in_seq", "- &hello\n    Meat: pork\n    Starch: potato\n- banana\n- *hello\n", "single", True, True),
    ("anchor_indentless_seq", "a: &s\n- 1\n- 2\nb: *s\n", "single", True, False),
    ("anchor_empty_null", "a: &e\nb: *e\n", "single", True, False),
    ("anchor_shadowing", "- &a first\n- *a\n- &a second\n- *a\n", "single", True, False),
    ("anchor_in_flow", "[&x {k: 1}, *x]\n", "single", True, False),
    ("merge_inline_map", "mapping:\n  name: Joe\n  <<:\n    age: 38\n", "single", True, True),
    ("merge_override_after", "base: &b\n  x: 1\n  y: 2\nderived:\n  <<: *b\n  y: 99\n", "single", True, False),
    ("merge_override_before", "base: &b\n  x: 1\n  y: 2\nderived:\n  x: 100\n  <<: *b\n", "single", False, False),  # Ruby Psych 3.1 bug: overwrites earlier explicit key; YAML merge spec & Symfony YAML preserve explicit key
    ("merge_multi_precedence", "a: &a\n  x: 1\n  y: 2\nb: &b\n  y: 20\n  z: 30\nc:\n  <<: [*a, *b]\n  x: 100\n", "single", True, False),
    ("merge_in_flow", "a: &a {x: 1, y: 2}\nb: {<<: *a, y: 9}\n", "single", True, False),

    # --- Typed scalars (YAML 1.2 Core Schema + ISO dates) ---
    ("scalars_shared", "n: null\nt: ~\nb1: true\nb2: false\ni1: 0\ni2: -42\nh: 0x1a\nf1: 3.5\nf2: .5\nf3: 5.\ninf: .inf\nninf: -.inf\nnan: .nan\n", "single", True, False),
    ("scalars_neg_zero", "-0.0\n", "single", True, False),
    ("scalars_extreme_floats", "[1e500, -1e500, 1e-500, -1e-500]\n", "single", False, False),
    ("scalars_yaml12_only", "y: yes\nn: no\nno_upper: NO\noct: 0o777\nlead0: 0777\nsci: 1e5\n", "single", False, False),
    ("scalars_dates", "d: 2026-12-25\nts: 2001-12-15T02:59:43.1Z\ntz: 2001-12-14t21:59:43.1-05:00\nbad: 2023-02-29\ncentury_nonleap: 1900-02-29\ncentury_leap: 2000-02-29\n", "single", True, False),
    ("tags_core", "[!!str 123, !!str true, !!str null, !!int 42, !!float 7, !!bool true, !!null ~]\n", "single", True, False),
    ("tags_next_line", "a: !!str\n  123\nb: !!str\n  true\nc: !!float\n  42\n", "single", True, False),
    ("tags_next_line_root", "--- !!str\n123\n", "single", True, False),
    ("tags_nonspecific_yaml12", "[! 123, ! true, ! null]\n", "single", False, False),  # YAML 1.2 §6.9.1 non-specific '!' forces string

    # --- Multi-document streams ---
    ("multi_basic", "---\na: 1\n---\nb: 2\n...\n", "multi", True, False),
    ("multi_inline_roots", "--- 1\n--- \"two\"\n--- [3, 4]\n--- {k: v}\n", "multi", True, False),
    ("multi_empty_docs", "---\n...\n---\n---\n42\n", "multi", True, False),
    ("multi_block_scalar", "--- |\n  hello\n---\nworld\n", "multi", True, False),

    # --- Syntax errors (must reject on both purs-symfony-yaml and LibYAML) ---
    ("err_tab_indent", "a:\n\tb: 1\n", "error", True, False),
    ("err_inline_map_val", "a: b: c\n", "error", True, False),
    ("err_unclosed_seq", "[1, 2\n", "error", True, False),
    ("err_unclosed_map", "{a: 1\n", "error", True, False),
    ("err_bad_escape", "a: \"bad\\q\"\n", "error", True, False),
    ("err_undefined_alias", "a: *nope\n", "error", True, False),
    ("err_bad_block_header", "a: |0\n  x\n", "error", True, False),
    ("err_dup_yaml_dir", "%YAML 1.2\n%YAML 1.2\n---\n1\n", "error", True, False),
    ("err_dup_tag_dir", "%TAG !e! tag:a/\n%TAG !e! tag:b/\n---\n!e!x 1\n", "error", True, False),
    ("err_unicode_U_high_bit", "a: \"\\U80000000\"\n", "error", True, False),
    ("err_unicode_U_max", "a: \"\\UFFFFFFFF\"\n", "error", True, False),
    ("err_alias_anchor_implicit_key", "a: &x foo\n&y *x : bar\n", "error", True, False),
    ("err_dq_doc_marker", "a: \"hello\n---\nworld\"\n", "error", True, False),
    ("err_sq_doc_marker", "a: 'hello\n---\nworld'\n", "error", True, False),
    ("err_multiline_implicit_key_dq_esc", "\"hello \\\n  world\": 1\n", "error", True, False),
    ("err_flow_multiline_implicit_key", "{a\nb: 1}\n", "error", True, False),
    ("err_pct_plain_start", "a: %foo\n", "error", True, False),
    ("err_pipe_flow_start", "[|foo]\n", "error", True, False),
    ("err_gt_flow_start", "[>foo]\n", "error", True, False),
    ("err_raw_nul", "a: foo\x00bar\n", "error", True, False),
    ("err_tab_after_dash_map", "-\ta: 1\n  b: 2\n", "error", True, False),
]


def run_ruby_oracle(cases):
    """Run all check_ruby cases in a single Ruby subprocess using Psych/LibYAML."""
    payload = [{"name": n, "yaml": y, "mode": m} for (n, y, m, r, _) in cases if r]
    ruby_code = r'''
require 'yaml'
require 'json'
require 'date'

def to_canon(v)
  case v
  when NilClass
    nil
  when TrueClass, FalseClass, Integer, String
    v
  when Float
    if v.nan?
      {"$float" => "NaN"}
    elsif v.infinite? == 1
      {"$float" => "Inf"}
    elsif v.infinite? == -1
      {"$float" => "-Inf"}
    elsif v == 0.0 && Math.atan2(v, -1.0) < 0.0
      {"$float" => "-0.0"}
    else
      v
    end
  when Time
    # Normalize to ISO-8601
    frac = v.nsec > 0 ? ("." + format("%09d", v.nsec).sub(/0+\z/, "")) : ""
    tz = if v.utc? || v.utc_offset == 0
           "Z"
         else
           off = v.utc_offset / 60
           sign = off < 0 ? "-" : "+"
           off = off.abs
           format("%s%02d:%02d", sign, off / 60, off % 60)
         end
    {"$date" => v.strftime("%Y-%m-%dT%H:%M:%S") + frac + tz}
  when Date
    {"$date" => v.strftime("%Y-%m-%d")}
  when Array
    v.map { |x| to_canon(x) }
  when Hash
    if v.keys.all? { |k| k.is_a?(String) }
      out = {}
      v.each { |k, val| out[k] = to_canon(val) }
      out
    else
      {"$map" => v.map { |k, val| [to_canon(k), to_canon(val)] }}
    end
  else
    v.to_s
  end
end

cases = JSON.parse(STDIN.read)
results = {}
cases.each do |c|
  begin
    if c["mode"] == "multi"
      docs = YAML.load_stream(c["yaml"]).map { |d| to_canon(d) }
      results[c["name"]] = {"ok" => true, "val" => docs}
    else
      val = YAML.safe_load(c["yaml"], permitted_classes: [Date, Time], aliases: true)
      results[c["name"]] = {"ok" => true, "val" => to_canon(val)}
    end
  rescue => e
    results[c["name"]] = {"ok" => false, "err" => e.message.lines.first.to_s.strip}
  end
end
puts JSON.generate(results)
'''
    proc = subprocess.run(
        ["ruby", "-e", ruby_code],
        input=json.dumps(payload),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        check=True,
    )
    return json.loads(proc.stdout)


def run_yamljs_oracle(cases):
    """Run all check_yamljs cases in a single Node subprocess using yamljs."""
    yamljs_path = Path("/opt/homebrew/lib/node_modules/yamljs")
    if not yamljs_path.exists():
        return None
    payload = [{"name": n, "yaml": y} for (n, y, m, _, yj) in cases if yj and m == "single"]
    node_code = r'''
const fs = require('fs');
const Y = require('/opt/homebrew/lib/node_modules/yamljs');
const cases = JSON.parse(fs.readFileSync(0, 'utf8'));
const out = {};
for (const c of cases) {
  try {
    out[c.name] = { ok: true, val: Y.parse(c.yaml) };
  } catch (e) {
    out[c.name] = { ok: false, err: String(e) };
  }
}
process.stdout.write(JSON.stringify(out));
'''
    proc = subprocess.run(
        ["node", "-e", node_code],
        input=json.dumps(payload),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        check=True,
    )
    return json.loads(proc.stdout)


def canonical_eq(a, b):
    """Compare two canonical JSON values (ignoring dict key order only for Ruby Hash vs ordered YMap if needed,
    though Ruby preserves insertion order too; handles int vs float 5.0 == 5 only when same type)."""
    if type(a) is bool or type(b) is bool:
        return type(a) is type(b) and a == b
    if isinstance(a, (int, float)) and isinstance(b, (int, float)):
        return type(a) is type(b) and a == b
    if isinstance(a, list) and isinstance(b, list):
        return len(a) == len(b) and all(canonical_eq(x, y) for x, y in zip(a, b))
    if isinstance(a, dict) and isinstance(b, dict):
        if set(a.keys()) != set(b.keys()):
            return False
        return all(canonical_eq(a[k], b[k]) for k in a.keys())
    return a == b


def main():
    parser = argparse.ArgumentParser(description="Differential YAML oracle verifier")
    parser.add_argument("--dump", help="Write deterministic per-case output log for parity diffing")
    parser.add_argument("--skip-external", action="store_true", help="Skip Ruby/yamljs comparison (dump only)")
    parser.add_argument("cmd", nargs=argparse.REMAINDER, help="Command prefix for purs-symfony-yaml CLI (after --)")
    args = parser.parse_args()

    cmd = args.cmd
    if cmd and cmd[0] == "--":
        cmd = cmd[1:]
    if not cmd:
        print("ERROR: missing target CLI command after --", file=sys.stderr)
        sys.exit(2)

    ruby_res = None if args.skip_external else run_ruby_oracle(ORACLE_CASES)
    yamljs_res = None if args.skip_external else run_yamljs_oracle(ORACLE_CASES)

    passed = 0
    failed = 0
    ruby_matched = 0
    yamljs_matched = 0
    dump_lines = []

    with tempfile.TemporaryDirectory() as tmpdir:
        tmp = Path(tmpdir)
        manifest_lines = []
        case_map = {}
        for name, yml, mode, check_ruby, check_yamljs in ORACLE_CASES:
            fpath = tmp / f"{name}.yaml"
            fpath.write_text(yml, encoding="utf-8")
            subcmd = "multi" if mode == "multi" else "parse"
            manifest_lines.append(f"{subcmd}\t{name}\t{fpath}")
            case_map[name] = (yml, mode, check_ruby, check_yamljs)

        manifest_path = tmp / "manifest.tsv"
        manifest_path.write_text("\n".join(manifest_lines) + "\n", encoding="utf-8")

        proc = subprocess.run(
            cmd + ["batch", str(manifest_path)],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        if proc.returncode != 0:
            print(f"FATAL: batch command failed (exit {proc.returncode}): {proc.stderr}", file=sys.stderr)
            sys.exit(1)

        got = {}
        for line in proc.stdout.split("\n"):
            if not line:
                continue
            parts = line.split("\t", 2)
            if len(parts) == 3:
                got[parts[0]] = (parts[1], parts[2])

        for name, yml, mode, check_ruby, check_yamljs in ORACLE_CASES:
            if name not in got:
                failed += 1
                print(f"FAIL [{name}]: missing from batch output")
                continue
            status, payload = got[name]
            if mode == "error":
                if status == "ERR":
                    passed += 1
                    dump_lines.append(f"{name}: ERR {payload}")
                    if ruby_res is not None and check_ruby:
                        if not ruby_res[name]["ok"]:
                            ruby_matched += 1
                        else:
                            failed += 1
                            print(f"ORACLE DIFF [{name}]: Ruby accepted what we rejected: {ruby_res[name]}")
                else:
                    failed += 1
                    print(f"FAIL [{name}]: expected error, got OK {payload!r}")
            else:
                if status != "OK":
                    failed += 1
                    print(f"FAIL [{name}]: unexpected error: {payload}")
                    continue
                dump_lines.append(f"{name}: OK {payload}")
                try:
                    actual = json.loads(payload)
                except json.JSONDecodeError as exc:
                    failed += 1
                    print(f"FAIL [{name}]: invalid JSON output {payload!r}: {exc}")
                    continue

                ok = True
                if ruby_res is not None and check_ruby:
                    rr = ruby_res[name]
                    if not rr["ok"]:
                        ok = False
                        print(f"RUBY ORACLE ERR [{name}]: {rr['err']} (ours={actual!r})")
                    elif not canonical_eq(actual, rr["val"]):
                        ok = False
                        print(f"RUBY ORACLE MISMATCH [{name}]:\n  ours: {actual!r}\n  ruby: {rr['val']!r}")
                    else:
                        ruby_matched += 1

                if yamljs_res is not None and check_yamljs:
                    yr = yamljs_res[name]
                    if yr["ok"] and canonical_eq(actual, yr["val"]):
                        yamljs_matched += 1
                    else:
                        ok = False
                        print(f"YAMLJS ORACLE MISMATCH [{name}]:\n  ours  : {actual!r}\n  yamljs: {yr!r}")

                if ok:
                    passed += 1
                else:
                    failed += 1

    if args.dump:
        Path(args.dump).write_text("\n".join(dump_lines) + "\n", encoding="utf-8")

    total = len(ORACLE_CASES)
    ext_info = ""
    if not args.skip_external:
        ruby_total = sum(1 for c in ORACLE_CASES if c[3])
        yj_total = sum(1 for c in ORACLE_CASES if c[4])
        ext_info = f" (Ruby Psych/LibYAML: {ruby_matched}/{ruby_total}, yamljs: {yamljs_matched}/{yj_total})"
    print(f"Oracle differential suite: {passed} / {total} passed{ext_info}")
    if failed > 0:
        sys.exit(1)


if __name__ == "__main__":
    main()
