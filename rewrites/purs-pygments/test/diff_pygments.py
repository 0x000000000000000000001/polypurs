#!/usr/bin/env python3
"""
Differential oracle comparing purs-pygments against real CPython Pygments 2.21.1
across 80 diverse Python, JSON, and JavaScript test cases (HTML and ANSI formats).
"""

import json
import os
import subprocess
import sys
import tempfile

PY_PKGS = os.environ.get("POLYPURS_PY_PKGS", "")
if os.path.isdir(PY_PKGS) and PY_PKGS not in sys.path:
    sys.path.insert(0, PY_PKGS)

import pygments
from pygments.formatters import HtmlFormatter, Terminal256Formatter
from pygments.lexers import JavascriptLexer, JsonLexer, PythonLexer

LEXERS = {
    "python": PythonLexer(),
    "json": JsonLexer(),
    "javascript": JavascriptLexer(),
}

CASES = [
    # --- Python: preprocessing, whitespace, comments ---
    {"id": "py_empty", "lang": "python", "code": ""},
    {"id": "py_only_nl", "lang": "python", "code": "\n\n\n"},
    {"id": "py_crlf_bom", "lang": "python", "code": "\ufeffx = 1\r\ny = 2\r\n"},
    {"id": "py_leading_trailing_nl", "lang": "python", "code": "\n\nx = 42\n\n"},
    {"id": "py_no_trailing_nl", "lang": "python", "code": "x = 1 + 2"},
    {"id": "py_hashbang_comment", "lang": "python", "code": "#!/usr/bin/env python3\n# top comment\nx = 1  # inline\n"},
    {"id": "py_hashbang_empty", "lang": "python", "code": "#!\nx = 1\n"},
    {"id": "py_line_continuation", "lang": "python", "code": "a = 1 + \\\n    2\nb = \\"},

    # --- Python: docstrings & strings ---
    {"id": "py_docstrings", "lang": "python", "code": '"""Module doc.\n\nSecond line."""\n    \'\'\'Indented doc.\'\'\'\nr"""Raw doc \\n."""\nrb"""Raw bytes."""\nu"""Uni doc."""\n'},
    {"id": "py_docstring_vs_expr", "lang": "python", "code": 'x = """not a doc"""\nf"""f-string not doc {x}"""\n"""doc""" + "tail"\n"""esc \\""" rest"""\n'},
    {"id": "py_string_prefixes", "lang": "python", "code": "a = 's'\nb = \"d\"\nc = r'raw\\n\\'\\\\'\nd = b\"\\x41\\101\\n\\u0041\"\ne = rb'rawbytes'\nf = br\"bytesraw\"\ng = u\"\\N{LATIN SMALL LETTER A}\\u0041\\U00000041\"\n"},
    {"id": "py_string_escapes", "lang": "python", "code": 's = "a\\nb\\tc\\r\\a\\b\\f\\v\\\\\\"\\\'\\0\\7\\77\\377\\xfe\\z"\ns2 = "line\\\ncont"\n'},
    {"id": "py_percent_format", "lang": "python", "code": '"%s %% %(name)d %+08.2f %-10s %*.*s %#x %ld %E %G %a %z %"\n'},
    {"id": "py_brace_format", "lang": "python", "code": '"{} {0} {name} {a.b[0]!r:^10.2f} {:0>8,d} {:>>5} {:} {{}} {unclosed"\n'},
    {"id": "py_fstrings_basic", "lang": "python", "code": 'x = f"hello {name}! {a + b}"\ny = rf"raw \\n {{lit}} {val!r:>10}"\nz = FR\'{x=!s:.3f}\'\n'},
    {"id": "py_fstrings_nested", "lang": "python", "code": 's = f"outer {d[\'k\']} {f\'inner {x}\'} {[i for i in range(3)]} {async for y in z}"\n'},
    {"id": "py_fstrings_multiline", "lang": "python", "code": 's = f"""line 1 {x}\nline 2 {y + 1}\n{{escaped}}\n"""\nt = t"template {a}"\nrt = rt"raw template {b}"\n'},
    {"id": "py_triple_strings", "lang": "python", "code": 'a = """hello\n%s {0}\n\\nworld"""\nb = r"""raw\\n\\"triple"""\nc = b\'\'\'bytes\\x00\'\'\'\n'},
    {"id": "py_unclosed_string_nl", "lang": "python", "code": 'x = "unclosed\ny = 2\n'},

    # --- Python: numbers ---
    {"id": "py_numbers", "lang": "python", "code": "a = [0, 42, 1_000_000, 0xDEAD_BEEF, 0X1a, 0b1010_0101, 0B11, 0o755, 0O1_2]\nb = [3.14, .5, 1., 1_0.2_5, 1e5, 2.5E-3, 1_0e+2, 2e3j, 1.5j, 1j, 0.0]\n"},

    # --- Python: keywords, soft-keywords, declarations, imports ---
    {"id": "py_keywords", "lang": "python", "code": "async def gen(xs):\n    global g\n    nonlocal n\n    assert xs is not None and True or False\n    yield from xs\n    yield 1\n    for x in xs:\n        if x > 0:\n            continue\n        elif x < 0:\n            break\n        else:\n            pass\n    del g\n    return lambda v: v + 1\n"},
    {"id": "py_try_with", "lang": "python", "code": "with open('f') as fh:\n    try:\n        raise ValueError('bad') from None\n    except (ValueError, KeyError) as e:\n        raise RuntimeError from e\n    finally:\n        pass\n"},
    {"id": "py_imports", "lang": "python", "code": "import os\nimport os.path as p, sys, json as j\nfrom . import local_mod\nfrom ..pkg.sub import Alpha as A, Beta\nlazy import math\nlazy from collections import defaultdict\n"},
    {"id": "py_def_class_magic", "lang": "python", "code": "@dataclass\n@app.route('/api')\nclass Vector(Base):\n    __slots__ = ('x', 'y')\n    def __init__(self, x, y):\n        self.x = x\n        self.len = len(self.__dict__)\n    def __repr__(self):\n        return f'Vector({self.x}, {self.y})'\n    def compute(cls):\n        return cls.__name__, __file__, Ellipsis, NotImplemented\n"},
    {"id": "py_soft_match_case", "lang": "python", "code": "match cmd:\n    case ['quit']:\n        pass\n    case ['move', x, _]:\n        pass\n    case _ if flag:\n        pass\n    case a_b:\n        pass\n    case x_1, _:\n        pass\nmatch True:\n    case None:\n        pass\nmatch = 1\ncase = 2\nmatch(x)\nmatch + 1\nmatch if:\n"},
    {"id": "py_builtins_exceptions", "lang": "python", "code": "xs = list(map(str, range(len(dict(a=1)))))\nif isinstance(xs, tuple) and hasattr(xs, 'count'):\n    print(sum([abs(-1), max(1, 2), min(3, 4), round(1.5)]))\ntry:\n    1 / 0\nexcept (ZeroDivisionError, FileNotFoundError, ModuleNotFoundError, RecursionError):\n    pass\nobj.len(obj.int, obj.ValueError, obj.self)\n"},
    {"id": "py_ops_punct_errors", "lang": "python", "code": "a := (b << 2) >> 1\nc = a != b == d <= e >= f ** 2 // 3 % 4 ~ 5 ^ 6 & 7 | 8\nm = A @ B\nerr = ! $ `\n"},
    {"id": "py_html_escape", "lang": "python", "code": 'html = "<div class=\'x\'>a & b < c > d</div>"\nif a < b and c > d & e:\n    # comment with <tag> & "quotes"\n    pass\n'},
    {"id": "py_unicode_ident", "lang": "python", "code": "café = 3.14\nπ = café * 2\ndef résumé(α, β):\n    return α + β\n"},
    {"id": "py_class_error", "lang": "python", "code": "class 123:\n    pass\ndef ():\n    pass\n"},
    {"id": "py_fstring_braces", "lang": "python", "code": 's = f"{ {1: 2}[1] } { (1, 2) } { [3, 4] }"\n'},
    {"id": "py_doc_unclosed", "lang": "python", "code": '"""unclosed docstring\nline 2\n'},
    {"id": "py_raw_backslash_quote", "lang": "python", "code": 'a = r"foo\\"bar"\nb = r\'a\\\'b\\\\\'\n'},
    {"id": "py_weird_numbers", "lang": "python", "code": "a = 0b2\nb = 0o8\nc = 0xG\nd = 1e+\ne = 1e\nf = .e5\n"},
    {"id": "py_multiline_def", "lang": "python", "code": "def \\\n    foo(x: int) -> str:\n    return str(x)\n"},

    # --- JSON ---
    {"id": "json_empty_obj", "lang": "json", "code": "{}\n"},
    {"id": "json_empty_arr", "lang": "json", "code": "[]\n"},
    {"id": "json_basic", "lang": "json", "code": '{"name": "pygments", "version": 2.21, "active": true, "deprecated": false, "extra": null}\n'},
    {"id": "json_nested", "lang": "json", "code": '{\n  "users": [\n    {"id": 1, "tags": ["admin", "dev"], "score": -42.5e+2},\n    {"id": 2, "tags": [], "score": 0.001E-4}\n  ]\n}\n'},
    {"id": "json_escapes", "lang": "json", "code": '{"esc": "a\\nb\\tc\\r\\b\\f\\\\\\"\\/\\u0041\\u00e9", "bad_u": "\\u12\\""}\n'},
    {"id": "json_comments", "lang": "json", "code": '{\n  // single line comment\n  "key1" /* inline block */ : "val1",\n  "key2" // trailing comment\n  : [1, 2, 3],\n  /* multi\n     line *** */\n  "key3": true\n}\n'},
    {"id": "json_html_escape", "lang": "json", "code": '{"<tag>&": "a < b & c > d \'q\' \\"dq\\""}\n'},
    {"id": "json_permissive_nums_consts", "lang": "json", "code": '[--1--, 1...eee, trustful, falsenull]\n'},
    {"id": "json_errors", "lang": "json", "code": '{"a": @invalid, "b": / 1, "c": "unclosed'},
    {"id": "json_unclosed_comment", "lang": "json", "code": '{"a": 1} /* unclosed comment'},
    {"id": "json_trailing_slash", "lang": "json", "code": '{"a": 1}/'},
    {"id": "json_multi_keys_before_colon", "lang": "json", "code": '"a" "b" : "c"\n'},
    {"id": "json_colon_punct_chain", "lang": "json", "code": '{"a":[1,2],"b":::3}\n'},
    {"id": "json_crlf_tabs", "lang": "json", "code": "{\r\n\t\"k\":\t\"v\"\r\n}\r\n"},
    {"id": "json_empty", "lang": "json", "code": ""},
    {"id": "json_unicode", "lang": "json", "code": '{"clé": "données 日本語 🚀"}\n'},
    {"id": "json_comment_before_eof", "lang": "json", "code": '{"a": 1} // eof comment'},
    {"id": "json_slash_after_string", "lang": "json", "code": '"str" / 5\n'},

    # --- JavaScript ---
    {"id": "js_empty", "lang": "javascript", "code": ""},
    {"id": "js_hashbang_comments", "lang": "javascript", "code": "#!/usr/bin/env node\n<!-- html comment\n// single line\n/* multi\n   line */\nconst x = 1;\n"},
    {"id": "js_declarations_keywords", "lang": "javascript", "code": "import foo, { bar as baz } from './mod.js';\nexport default class Sub extends Base {\n  static count = 0;\n  #secret = 42;\n  constructor(x) {\n    super(x);\n    this.x = x;\n  }\n  async *gen(items) {\n    for (const item of items) {\n      if (item in obj) yield await item;\n      else continue;\n    }\n  }\n}\n"},
    {"id": "js_reserved_constants", "lang": "javascript", "code": "const a = [true, false, null, NaN, Infinity, undefined];\n// reserved words\nlet x = interface + private + protected + public + enum + abstract + volatile;\n"},
    {"id": "js_builtins_exceptions", "lang": "javascript", "code": "const buf = new Uint8ClampedArray(new ArrayBuffer(16));\nconst m = new Map(), s = new Set(), p = Promise.resolve(JSON.stringify(Math.PI));\nconst u = encodeURIComponent(decodeURI(globalThis.location));\ntry { throw new TypeError('oops'); } catch (e) { if (e instanceof RangeError || e instanceof Error) console.log(e); }\n"},
    {"id": "js_numbers", "lang": "javascript", "code": "const nums = [0, 00, 07, 08, 42, 0n, 123n, 0b1010n, 0B11, 0o755n, 0O12, 0xFFn, 0X1a, .5, 1., 3.14e-2, 2E+5];\n"},
    {"id": "js_operators", "lang": "javascript", "code": "a === b !== c ??= d ?? e;\nx <<= 1; x >>= 2; x >>>= 3; x >>> 1;\ny **= 2; y &&= z; y ||= w; y += 1; y -= 1; y *= 2; y /= 2; y %= 3; y &= 1; y |= 2; y ^= 3;\nconst f = (...args) => typeof args[0] === 'object' ? ++a : --b + ~c;\ndelete obj.k; void 0;\n"},
    {"id": "js_regex_vs_div", "lang": "javascript", "code": "const r1 = /hello\\s+world/gi;\nconst r2 = /a[\\/]b[^\\]]+c/msuyd;\nconst d = (a + b) / c / 2;\nreturn /end$/;\n/sol/g.test(s);\n"},
    {"id": "js_bad_regex", "lang": "javascript", "code": "/unclosed regex here\nconst ok = 1;\n"},
    {"id": "js_strings_templates", "lang": "javascript", "code": 'const a = "double \\" \\\\ str";\nconst b = \'single \\\' str\';\nconst c = `hello ${name} and ${a + b}! \\${esc} $x \\`done\\``;\nconst d = `outer ${`inner ${1 + 2}`} end`;\n'},
    {"id": "js_template_obj", "lang": "javascript", "code": "const s = `val=${ {k: 1} } tail`;\n"},
    {"id": "js_method_shorthand", "lang": "javascript", "code": "const o = {\n  foo() {\n    return 1;\n  },\n};\nfoo.bar() {\n  return 2;\n}\n"},
    {"id": "js_ident_dollar_uni", "lang": "javascript", "code": "const $el = _foo$1;\nconst \\u0061bc = café;\nfor$x = 1;\n"},
    {"id": "js_html_escape", "lang": "javascript", "code": "const html = `<div class=\"a\">${x < y && y > z} &amp;</div>`;\n// <script> & \"quotes\"\n"},
    {"id": "js_switch_try_do", "lang": "javascript", "code": "do {\n  switch (k) {\n    case 1: break;\n    default: debugger;\n  }\n} while (false);\ntry { throw new SyntaxError(); } catch (err) {} finally {}\n"},
    {"id": "js_multiline_str_backslash", "lang": "javascript", "code": 'const s = "line1\\\nline2";\nconst x = 1 \\\n+ 2;\n'},
    {"id": "js_slash_after_comment", "lang": "javascript", "code": "// comment\n  /regex_after_comment/g\n/* block */\n/regex2/i\n"},
    {"id": "js_unclosed_comment", "lang": "javascript", "code": "const x = 1; /* unclosed\nconst y = 2;\n"},
    {"id": "js_unclosed_str", "lang": "javascript", "code": 'const x = "unclosed\n'},
    {"id": "js_regex_invalid_flag", "lang": "javascript", "code": "const x = /abc/z;\n"},
    {"id": "js_private_and_errors", "lang": "javascript", "code": "class C { #a = 1; #_b = 2; }\nconst bad = @;\n"},
    {"id": "js_crlf", "lang": "javascript", "code": "const a = 1;\r\nconst b = 2;\r\n"},

    # --- ANSI Terminal256Formatter parity ---
    {"id": "ansi_py", "lang": "python", "format": "ansi", "code": 'def greet(name):\n    """Say hi."""\n    return f"Hello, {name}!"\n'},
    {"id": "ansi_json", "lang": "json", "format": "ansi", "code": '{"ok": true, "count": 42, "msg": "hi"}\n'},
    {"id": "ansi_js", "lang": "javascript", "format": "ansi", "code": "const fn = (x) => /ab/g.test(`v=${x}`);\n"},
    {"id": "ansi_py_multiline_doc", "lang": "python", "format": "ansi", "code": '"""Line 1\n\nLine 3"""\nx = 1\n'},
    {"id": "ansi_js_comments", "lang": "javascript", "format": "ansi", "code": "/* a\nb */\nlet k = null;\n"},
]


def pygments_expected(case):
    lexer = LEXERS[case["lang"]]
    fmt = case.get("format", "html")
    if fmt == "ansi":
        formatter = Terminal256Formatter()
    else:
        formatter = HtmlFormatter()
    return pygments.highlight(case["code"], lexer, formatter)


def main():
    if len(sys.argv) > 1:
        purs_cmd = sys.argv[1:]
    else:
        purs_cmd = ["node", "-e", 'import("./output/Main/index.js").then(m => m.main())', "--"]

    with tempfile.TemporaryDirectory() as td:
        cases_path = os.path.join(td, "cases.json")
        out_path = os.path.join(td, "out.json")
        with open(cases_path, "w", encoding="utf-8") as f:
            json.dump(CASES, f)

        subprocess.run(purs_cmd + ["batch", cases_path, out_path], check=True)

        with open(out_path, "r", encoding="utf-8") as f:
            results = json.load(f)

    by_id = {r["id"]: r for r in results}
    passed = 0
    failed = []
    for c in CASES:
        cid = c["id"]
        exp = pygments_expected(c)
        r = by_id.get(cid)
        if not r or not r.get("ok"):
            failed.append((cid, f"error: {r}"))
            continue
        act = r["out"]
        if act == exp:
            passed += 1
        else:
            # Find first differing index
            pos = next((i for i, (a, b) in enumerate(zip(exp, act)) if a != b), min(len(exp), len(act)))
            failed.append((
                cid,
                f"mismatch at char {pos} (exp len={len(exp)}, act len={len(act)}):\n"
                f"    code    : {c['code']!r}\n"
                f"    expected: {exp[max(0, pos - 30):pos + 80]!r}\n"
                f"    actual  : {act[max(0, pos - 30):pos + 80]!r}",
            ))

    print(f"Differential oracle (Pygments {pygments.__version__}): {passed}/{len(CASES)} exact byte-for-byte matches")
    if failed:
        print(f"FAILURES ({len(failed)}):", file=sys.stderr)
        for cid, msg in failed[:15]:
            print(f"  [{cid}] {msg}", file=sys.stderr)
        sys.exit(1)


if __name__ == "__main__":
    main()
