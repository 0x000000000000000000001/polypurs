#!/usr/bin/env python3
"""
Differential oracle test suite comparing purs-jinja against real CPython Jinja2 3.1.6.
Runs 130+ test cases covering lexer, parser, inheritance, includes, macros, call,
loops, filters, tests, autoescaping, whitespace stripping, expressions, and edge cases.
Verifies 100% BYTE-FOR-BYTE identical HTML output.
"""

import json
import os
import subprocess
import sys
import tempfile

PY_PKGS = os.environ.get("POLYPURS_PY_PKGS", "")
if os.path.isdir(PY_PKGS) and PY_PKGS not in sys.path:
    sys.path.insert(0, PY_PKGS)

import jinja2


def build_cases():
    cases = []

    def add(cid, template, context=None, autoescape=True, extra_templates=None, entry="main.html"):
        tpls = dict(extra_templates or {})
        tpls[entry] = template
        cases.append({
            "id": cid,
            "templates": tpls,
            "entry": entry,
            "context": context or {},
            "autoescape": autoescape,
        })

    # --- 1. Literals, variables, primitives, strings ---
    add("001_plain_text", "Hello, world!")
    add("002_var_basic", "Hello {{ name }}!", {"name": "Alice"})
    add("003_undefined", "[{{ missing }}][{{ obj.missing }}]", {"obj": {}})
    add("004_primitives", "{{ a }}|{{ b }}|{{ c }}|{{ d }}|{{ e }}|{{ f }}",
        {"a": None, "b": True, "c": False, "d": 42, "e": 3.0, "f": 1.25})
    add("005_lit_values", "{{ true }}|{{ false }}|{{ none }}|{{ True }}|{{ False }}|{{ None }}|{{ 0 }}|{{ 3.5 }}")
    add("006_string_escapes", '{{ "a\\nb\\tc\\\\d\\"e" }}|{{ \'x\' \'y\' }}')
    add("007_unicode_text", "Café 日本語 🚀 {{ msg }}", {"msg": "Ümlaut & <tag>"})
    add("008_trailing_nl", "line1\nline2\n")
    add("009_double_trailing_nl", "line1\n\n")
    add("010_crlf_norm", "a\r\nb\r\nc\r\n")

    # --- 2. Autoescaping & Markup ---
    add("011_autoescape_all5", "{{ s }}", {"s": "<script>alert(\"x\" & 'y')</script>"})
    add("012_autoescape_off", "{{ s }}", {"s": "<b>hi & 'ok'</b>"}, autoescape=False)
    add("013_safe_filter", "{{ s | safe }}", {"s": "<b>bold & ok</b>"})
    add("014_escape_filter", "{{ s | escape }}|{{ s | e }}", {"s": "<a>"}, autoescape=False)
    add("015_double_escape_noop", "{{ s | escape | escape }}", {"s": "<x>"})
    add("016_tilde_breaks_markup", "{{ ('<b>' | safe) ~ '<i>' }}")
    add("017_plus_with_markup", "{{ ('<b>' | safe) + '<i>' }}|{{ '<i>' + ('<b>' | safe) }}")
    add("018_block_set_markup", "{% set b %}<b>{{ v }}</b>{% endset %}{{ b }}", {"v": "<&>"})
    add("019_block_set_noescape", "{% set b %}<b>{{ v }}</b>{% endset %}{{ b }}", {"v": "<&>"}, autoescape=False)
    add("020_macro_returns_markup", "{% macro tag(t) %}<em>{{ t }}</em>{% endmacro %}{{ tag('<&>') }}")
    add("021_list_repr_escaped", "{{ [1, 'a', true, none] }}")
    add("022_dict_repr_escaped", "{{ {'k': 'v', 'n': 2} }}")

    # --- 3. Comments, Whitespace Stripping, Raw ---
    add("023_comment_basic", "a{# hidden #}b")
    add("024_comment_multiline", "a{# line1\nline2 #}b")
    add("025_ws_strip_var", "  {{- 'hi' -}}  ")
    add("026_ws_strip_var_left", "  {{- 'hi' }}  ")
    add("027_ws_strip_var_right", "  {{ 'hi' -}}  ")
    add("028_ws_strip_block", "a  \n  {%- if true -%}  \n  hi  \n  {%- endif -%}  \n  b")
    add("029_ws_strip_comment", "a  \n  {#- comment -#}  \n  b")
    add("030_raw_basic", "{% raw %}{{ not_eval }} {% if x %} {# c #}{% endraw %}")
    add("031_raw_ws_strip", "  {%- raw -%}  {{ x }}  {%- endraw -%}  ")
    add("032_raw_then_expr", "{% raw %}{{ a }}{% endraw %}={{ a }}", {"a": 7})

    # --- 4. Arithmetic & Operator Precedence ---
    add("033_arith_basic", "{{ 2 + 3 * 4 }}|{{ (2 + 3) * 4 }}|{{ 10 - 3 - 2 }}")
    add("034_div_types", "{{ 4 / 2 }}|{{ 5 / 2 }}|{{ 7 // 2 }}|{{ -7 // 2 }}|{{ 7 % 2 }}|{{ -7 % 2 }}")
    add("035_pow_ops", "{{ 2 ** 3 }}|{{ 2 ** 0 }}|{{ (-2) ** 2 }}|{{ -2 ** 2 }}|{{ 0 - 2 ** 2 }}")
    add("036_unary_ops", "{{ -5 }}|{{ +5 }}|{{ -x }}|{{ -x | abs }}|{{ -(x | abs) }}", {"x": 5})
    add("037_concat_prec", "{{ 'a' ~ 'b' ~ 3 }}|{{ 'v=' ~ (1 + 2) }}|{{ 'a' ~ 'b' | upper }}")
    add("038_str_list_mul", "{{ 'ab' * 3 }}|{{ 3 * 'xy' }}|{{ [1, 2] * 2 }}|{{ 'a' * 0 }}")
    add("039_list_add", "{{ [1, 2] + [3, 4] }}")
    add("040_float_arith", "{{ 1.5 + 2.25 }}|{{ 5.0 - 1.5 }}|{{ 2.5 * 2 }}|{{ 7.5 // 2.0 }}")

    # --- 5. Comparisons, Logic, Ternary, Membership ---
    add("041_cmp_ops", "{{ 1 == 1 }}|{{ 1 != 2 }}|{{ 1 < 2 }}|{{ 2 <= 2 }}|{{ 3 > 2 }}|{{ 3 >= 3 }}|{{ 1 == 1.0 }}|{{ true == 1 }}")
    add("042_chained_cmp", "{{ 1 < x < 5 }}|{{ 1 < y < 5 }}|{{ 1 <= 1 <= 2 }}", {"x": 3, "y": 5})
    add("043_bool_logic", "{{ true and false }}|{{ false or 'fallback' }}|{{ 'ok' and 'yes' }}|{{ not false }}|{{ not '' }}")
    add("044_short_circuit", "{{ false and (1 / 0) }}|{{ true or (1 / 0) }}")
    add("045_ternary_full", "{{ 'yes' if a > 0 else 'no' }}|{{ 'yes' if b > 0 else 'no' }}", {"a": 1, "b": 0})
    add("046_ternary_no_else", "[{{ 'hi' if true }}][{{ 'hi' if false }}]")
    add("047_in_operator", "{{ 'a' in 'cat' }}|{{ 'z' in 'cat' }}|{{ 2 in [1, 2, 3] }}|{{ 9 not in [1, 2, 3] }}|{{ 'k' in d }}|{{ 'z' not in d }}",
        {"d": {"k": 1}})

    # --- 6. Data Structures, Indexing, Slicing, Methods ---
    add("048_list_dict_lits", "{{ [1, 2, 3,] }}|{{ {'a': 1, 'b': 2,} }}")
    add("049_attr_subscript", "{{ u.name }}|{{ u['role'] }}|{{ u.meta.score }}|{{ arr[0] }}|{{ arr[-1] }}",
        {"u": {"name": "Bob", "role": "admin", "meta": {"score": 99}}, "arr": [10, 20, 30]})
    add("050_list_slicing", "{{ a[1:4] }}|{{ a[:2] }}|{{ a[3:] }}|{{ a[-2:] }}|{{ a[::2] }}|{{ a[::-1] }}",
        {"a": [0, 1, 2, 3, 4]})
    add("051_str_slicing", "{{ s[1:5] }}|{{ s[-3:] }}|{{ s[::2] }}|{{ s[::-1] }}|{{ s[0] }}|{{ s[-1] }}",
        {"s": "abcdef"})
    add("052_dict_methods", "{{ d.get('a', 0) }}|{{ d.get('z', 9) }}|{{ d.keys() | list }}|{{ d.values() | list }}",
        {"d": {"a": 1, "b": 2}})
    add("053_str_methods", "{{ s.upper() }}|{{ s.lower() }}|{{ '  hi  '.strip() }}|{{ s.startswith('He') }}|{{ s.endswith('lo') }}|{{ 'a,b,c'.split(',') }}|{{ s.replace('l', 'L') }}",
        {"s": "Hello"})

    # --- 7. Control Flow & Loops ---
    add("054_if_elif_else", "{% if x < 0 %}neg{% elif x == 0 %}zero{% elif x < 10 %}small{% else %}big{% endif %}", {"x": 5})
    add("055_if_else_hit", "{% if x < 0 %}neg{% elif x == 0 %}zero{% else %}pos{% endif %}", {"x": 42})
    add("056_for_basic", "{% for x in items %}[{{ x }}]{% endfor %}", {"items": ["a", "b", "c"]})
    add("057_for_loop_vars",
        "{% for x in items %}{{ loop.index }},{{ loop.index0 }},{{ loop.revindex }},{{ loop.revindex0 }},{{ loop.first }},{{ loop.last }},{{ loop.length }},{{ loop.cycle('A', 'B') }};{% endfor %}",
        {"items": [10, 20, 30]})
    add("058_for_prev_next",
        "{% for x in [1, 2, 3] %}[{{ loop.previtem | default('-') }}<{{ x }}<{{ loop.nextitem | default('-') }}]{% endfor %}")
    add("059_for_if_filter",
        "{% for x in [1, 2, 3, 4, 5, 6] if x is even %}{{ loop.index }}/{{ loop.length }}={{ x }};{% else %}empty{% endfor %}")
    add("060_for_if_empty_else",
        "{% for x in [1, 3, 5] if x is even %}{{ x }}{% else %}no evens{% endfor %}")
    add("061_for_empty_else", "{% for x in [] %}{{ x }}{% else %}EMPTY{% endfor %}")
    add("062_for_unpack_kv", "{% for k, v in d.items() %}{{ k }}={{ v }};{% endfor %}", {"d": {"x": 1, "y": 2, "z": 3}})
    add("063_for_unpack_pairs", "{% for a, b in pairs %}({{ a }}+{{ b }}){% endfor %}", {"pairs": [[1, 2], [3, 4]]})
    add("064_for_nested",
        "{% for r in [1, 2] %}{% set outer = loop.index %}{% for c in ['a', 'b'] %}{{ outer }}:{{ loop.index }}={{ r }}{{ c }};{% endfor %}{% endfor %}")
    add("065_for_range",
        "{% for i in range(4) %}{{ i }}{% endfor %}|{% for i in range(2, 5) %}{{ i }}{% endfor %}|{% for i in range(0, 8, 2) %}{{ i }}{% endfor %}")
    add("066_for_dict_keys", "{% for k in d %}{{ k }},{% endfor %}", {"d": {"first": 1, "second": 2}})
    add("067_for_string_chars", "{% for ch in 'abc' %}[{{ ch }}]{% endfor %}")

    # --- 8. Set, Scoping, Filter Blocks ---
    add("068_set_basic", "{% set x = 10 %}{% set y = x * 2 %}{{ y }}")
    add("069_set_unpack", "{% set a, b = [7, 8] %}{{ a }}-{{ b }}")
    add("070_set_block", "{% set nav %}<ul><li>{{ item }}</li></ul>{% endset %}{{ nav }}", {"item": "A&B"})
    add("071_set_if_scope", "{% set x = 1 %}{% if true %}{% set x = 2 %}{% endif %}{{ x }}")
    add("072_set_for_scope", "{% set x = 1 %}{% for i in [10, 20] %}{% set x = i %}{{ x }},{% endfor %}after={{ x }}")
    add("073_filter_block", "{% filter upper %}hello {{ name }}{% endfilter %}", {"name": "world"})

    # --- 9. Macros & Call ---
    add("074_macro_basic", "{% macro greet(who) %}Hi {{ who }}!{% endmacro %}{{ greet('Ada') }} {{ greet('Grace') }}")
    add("075_macro_defaults", "{% macro btn(label, kind='primary', disabled=false) %}<button class=\"{{ kind }}\"{% if disabled %} disabled{% endif %}>{{ label }}</button>{% endmacro %}{{ btn('Save') }}{{ btn('Del', 'danger', true) }}{{ btn('Edit', disabled=true) }}")
    add("076_macro_kwargs", "{% macro pair(a, b=2) %}{{ a }}:{{ b }}{% endmacro %}{{ pair(b=9, a=4) }}")
    add("077_macro_call", "{% macro panel(title) %}<section><h2>{{ title }}</h2><div>{{ caller() }}</div></section>{% endmacro %}{% call panel('News & Info') %}<p>{{ body }}</p>{% endcall %}",
        {"body": "Hello <world>"})
    add("078_macro_call_args",
        "{% macro wrap_each(xs) %}<ul>{% for x in xs %}<li>{{ caller(x, loop.index) }}</li>{% endfor %}</ul>{% endmacro %}{% call(item, idx) wrap_each(['a', 'b']) %}#{{ idx }}={{ item | upper }}{% endcall %}")
    add("079_macro_nested",
        "{% macro badge(t) %}[{{ t }}]{% endmacro %}{% macro card(n, s) %}{{ n }} {{ badge(s) }}{% endmacro %}{{ card('Item', 'NEW') }}")

    # --- 10. Inheritance, super(), Includes ---
    add("080_extends_basic",
        "{% extends 'base.html' %}{% block body %}<p>Child {{ x }}</p>{% endblock %}",
        {"x": "OK"},
        extra_templates={"base.html": "<html><head><title>{% block title %}Default{% endblock %}</title></head><body>{% block body %}Base{% endblock %}</body></html>"})
    add("081_extends_super",
        "{% extends 'base.html' %}{% block title %}{{ super() }} | Shop{% endblock %}{% block body %}<div>{{ super() }} + Extra</div>{% endblock %}",
        extra_templates={"base.html": "T:{% block title %}Site{% endblock %} B:{% block body %}Core{% endblock %}"})
    add("082_extends_3level_super",
        "{% extends 'mid.html' %}{% block b %}[L3:{{ super() }}]{% endblock %}",
        extra_templates={
            "root.html": "ROOT({% block b %}L1{% endblock %})",
            "mid.html": "{% extends 'root.html' %}{% block b %}[L2:{{ super() }}]{% endblock %}",
        })
    add("083_extends_nested_blocks",
        "{% extends 'base.html' %}{% block inner %}REPLACED{% endblock %}",
        extra_templates={"base.html": "{% block outer %}[{% block inner %}ORIG{% endblock %}]{% endblock %}"})
    add("084_extends_child_set",
        "{% extends 'base.html' %}{% set section = 'Catalog' %}{% block main %}Main:{{ section }}{% endblock %}",
        extra_templates={"base.html": "<h1>{{ section }}</h1>{% block main %}{% endblock %}"})
    add("085_extends_base_macro",
        "{% extends 'base.html' %}{% block main %}{{ tag('hi') }}{% endblock %}",
        extra_templates={"base.html": "{% macro tag(s) %}<span>{{ s }}</span>{% endmacro %}{% block main %}{% endblock %}"})
    add("086_include_basic",
        "Before[{% include 'part.html' %}]After",
        {"user": "Ada"},
        extra_templates={"part.html": "Hi {{ user }}!"})
    add("087_include_nested",
        "{% include 'a.html' %}",
        {"v": 42},
        extra_templates={"a.html": "A({% include 'b.html' %})", "b.html": "B={{ v }}"})
    add("088_include_ignore_missing",
        "Start{% include 'nope.html' ignore missing %}End")
    add("089_extends_plus_include",
        "{% extends 'base.html' %}{% block body %}{% include 'item.html' %}{% endblock %}",
        {"name": "Widget"},
        extra_templates={
            "base.html": "{% include 'hdr.html' %}|{% block body %}{% endblock %}",
            "hdr.html": "HDR",
            "item.html": "ITEM:{{ name }}",
        })

    # --- 11. Built-in Filters (every single one!) ---
    add("090_f_upper_lower", "{{ 'HeLLo' | upper }}|{{ 'HeLLo' | lower }}")
    add("091_f_capitalize", "{{ 'hELLo WORLD' | capitalize }}|{{ '' | capitalize }}")
    add("092_f_title", "{{ 'hello world-foo bar_baz (test)' | title }}")
    add("093_f_trim", "[{{ '  hi  ' | trim }}][{{ '--hi--' | trim('-') }}]")
    add("094_f_replace", "{{ 'foo bar foo' | replace('foo', 'baz') }}|{{ 'foo bar foo' | replace('foo', 'baz', 1) }}")
    add("095_f_join", "{{ ['a', 'b', 'c'] | join(', ') }}|{{ items | join('|', attribute='k') }}",
        {"items": [{"k": "x"}, {"k": "y"}, {"k": "z"}]})
    add("096_f_length", "{{ [1, 2, 3] | length }}|{{ 'hello' | length }}|{{ {'a': 1, 'b': 2} | length }}|{{ missing | length }}")
    add("097_f_default", "{{ missing | default('N/A') }}|{{ '' | d('N/A') }}|{{ '' | d('N/A', true) }}|{{ 0 | default(99, true) }}|{{ 'ok' | default('N/A', true) }}")
    add("098_f_int", "{{ '42' | int }}|{{ 3.9 | int }}|{{ -3.9 | int }}|{{ 'bad' | int(7) }}|{{ 'ff' | int(0, 16) }}|{{ true | int }}")
    add("099_f_float", "{{ '3.5' | float }}|{{ 4 | float }}|{{ 'bad' | float(1.5) }}")
    add("100_f_round", "{{ 2.5 | round }}|{{ 3.5 | round }}|{{ 2.55 | round(1) }}|{{ 2.1 | round(0, 'ceil') }}|{{ 2.9 | round(0, 'floor') }}|{{ 42.55 | round(1, 'floor') }}")
    add("101_f_abs", "{{ -7 | abs }}|{{ 7 | abs }}|{{ -2.5 | abs }}")
    add("102_f_first_last", "{{ [10, 20, 30] | first }}|{{ [10, 20, 30] | last }}|{{ 'abcd' | first }}|{{ 'abcd' | last }}")
    add("103_f_reverse", "{{ [1, 2, 3] | reverse | list }}|{{ 'abcd' | reverse }}")
    add("104_f_sort_basic", "{{ [3, 1, 2] | sort }}|{{ [3, 1, 2] | sort(reverse=true) }}")
    add("105_f_sort_case", "{{ ['b', 'A', 'c', 'a'] | sort }}|{{ ['b', 'A', 'c', 'a'] | sort(case_sensitive=true) }}")
    add("106_f_sort_attr", "{{ rows | sort(attribute='age,name') | map(attribute='name') | join(',') }}",
        {"rows": [{"name": "Zoe", "age": 30}, {"name": "Amy", "age": 20}, {"name": "Bob", "age": 30}]})
    add("107_f_batch", "{{ [1, 2, 3, 4, 5] | batch(2) | list }}|{{ [1, 2, 3, 4, 5] | batch(2, 0) | list }}")
    add("108_f_slice", "{{ [1, 2, 3, 4, 5] | slice(3) | list }}|{{ [1, 2, 3, 4, 5] | slice(3, 'x') | list }}")
    add("109_f_truncate", "{{ 'foo bar baz qux' | truncate(9) }}|{{ 'foo bar baz qux' | truncate(9, true) }}|{{ 'foo bar baz qux' | truncate(11) }}|{{ 'foo bar baz qux' | truncate(11, false, '...', 0) }}")
    add("110_f_indent", "{{ 'a\nb\n\nc' | indent(2) }}||{{ 'a\nb\n\nc' | indent(2, true, true) }}||{{ 'a\nb' | indent('>> ', true) }}")
    add("111_f_wordcount", "{{ '  one two   three_4  ' | wordcount }}|{{ '' | wordcount }}")
    add("112_f_list_string", "{{ 'abc' | list }}|{{ 123 | string }}")
    add("113_f_map_filter", "{{ ['a', 'b'] | map('upper') | join('-') }}|{{ [' 1 ', ' 2 '] | map('trim') | map('int') | list }}")
    add("114_f_map_attr", "{{ items | map(attribute='n') | list }}|{{ items | map(attribute='m', default=0) | list }}",
        {"items": [{"n": "a", "m": 1}, {"n": "b"}]})
    add("115_f_select_reject", "{{ [1, 2, 3, 4, 5] | select('odd') | list }}|{{ [1, 2, 3, 4, 5] | reject('odd') | list }}|{{ [0, 1, '', 'a'] | select | list }}")
    add("116_f_selectattr_rejectattr",
        "{{ items | selectattr('ok') | map(attribute='id') | list }}|{{ items | rejectattr('ok') | map(attribute='id') | list }}|{{ items | selectattr('v', 'ge', 4) | map(attribute='id') | list }}",
        {"items": [{"id": 1, "ok": True, "v": 2}, {"id": 2, "ok": False, "v": 4}, {"id": 3, "ok": True, "v": 6}]})
    add("117_f_tojson", "{{ obj | tojson }}", {"obj": {"html": "<script>&'\"", "nums": [1, 2.5], "ok": True, "nil": None}})
    add("118_f_sum_min_max_unique", "{{ [1, 2, 3, 4] | sum }}|{{ [3, 1, 4, 2] | min }}|{{ [3, 1, 4, 2] | max }}|{{ ['a', 'B', 'A', 'b', 'c'] | unique | list }}")
    add("119_f_pipeline", "{{ '  hello <world>  ' | trim | upper | replace('WORLD', 'JINJA') }}")

    # --- 12. Built-in Tests (is / is not) ---
    add("120_t_defined_none", "{{ a is defined }}|{{ b is undefined }}|{{ b is not defined }}|{{ n is none }}|{{ a is not none }}",
        {"a": 1, "n": None})
    add("121_t_even_odd_div", "{{ 4 is even }}|{{ 5 is even }}|{{ 5 is odd }}|{{ 12 is divisibleby(4) }}|{{ 12 is divisibleby 5 }}")
    add("122_t_types", "{{ 's' is string }}|{{ 3 is string }}|{{ 3 is number }}|{{ 3.5 is number }}|{{ '3' is number }}|{{ 3 is integer }}|{{ 3.5 is float }}|{{ true is boolean }}")
    add("123_t_collections", "{{ {} is mapping }}|{{ [] is mapping }}|{{ [] is sequence }}|{{ 'ab' is sequence }}|{{ {} is iterable }}|{{ 5 is iterable }}")
    add("124_t_cmp_tests", "{{ 5 is eq(5) }}|{{ 5 is ne(4) }}|{{ 3 is lt(5) }}|{{ 5 is le(5) }}|{{ 6 is gt(5) }}|{{ 5 is ge(5) }}|{{ 'a' is in('cat') }}")
    add("125_t_case_escaped", "{{ 'abc' is lower }}|{{ 'Abc' is lower }}|{{ 'ABC' is upper }}|{{ ('<b>' | safe) is escaped }}|{{ '<b>' is escaped }}")

    # --- 13. Combined Realistic Scenarios ---
    add("126_table_render",
        "<table>{% for row in rows %}<tr class=\"{{ loop.cycle('odd', 'even') }}\"><td>{{ loop.index }}</td><td>{{ row.name | trim | title }}</td><td>{{ row.price | round(2) }}</td></tr>{% endfor %}</table>",
        {"rows": [{"name": "  alpha & beta  ", "price": 12.5}, {"name": "gamma-ray", "price": 9.995}]})
    add("127_nav_menu",
        "<nav>{% for item in menu %}<a href=\"{{ item.url }}\"{% if item.id == current %} class=\"active\"{% endif %}>{{ item.label }}</a>{% if not loop.last %} | {% endif %}{% endfor %}</nav>",
        {"current": "docs", "menu": [{"id": "home", "url": "/", "label": "Home"}, {"id": "docs", "url": "/docs", "label": "Docs & API"}]})
    add("128_nested_macros_inheritance",
        "{% extends 'layout.html' %}{% macro pill(txt, ok=true) %}<span class=\"{{ 'ok' if ok else 'warn' }}\">{{ txt | upper }}</span>{% endmacro %}{% block body %}{% for x in tags %}{{ pill(x.t, x.ok) }}{% endfor %}{% endblock %}",
        {"tags": [{"t": "fast", "ok": True}, {"t": "beta", "ok": False}]},
        extra_templates={"layout.html": "<main>{% block body %}{% endblock %}</main>"})
    add("129_complex_expr_chain",
        "{{ (items | selectattr('active') | map(attribute='score') | sum) + (bonus | default(0)) }}",
        {"items": [{"active": True, "score": 10}, {"active": False, "score": 99}, {"active": True, "score": 15}]})
    add("130_whitespace_heavy_layout",
        "<ul>\n{%- for x in xs %}\n  <li>{{ x }}</li>\n{%- endfor %}\n</ul>",
        {"xs": ["one", "two", "three"]})

    return cases


def render_with_cpython(case):
    loader = jinja2.DictLoader(case["templates"])
    env = jinja2.Environment(loader=loader, autoescape=case["autoescape"])
    tpl = env.get_template(case["entry"])
    return tpl.render(**case["context"])


def main():
    if "--" in sys.argv:
        idx = sys.argv.index("--")
        purs_cmd = sys.argv[idx + 1:]
    else:
        purs_cmd = ["node", "-e", 'import("./output/Main/index.js").then(m => m.main())', "--"]

    cases = build_cases()
    with tempfile.TemporaryDirectory() as td:
        cases_path = os.path.join(td, "cases.json")
        out_path = os.path.join(td, "out.json")
        with open(cases_path, "w", encoding="utf-8") as f:
            json.dump(cases, f, ensure_ascii=False)

        p = subprocess.run(purs_cmd + ["batch", cases_path, out_path], capture_output=True, text=True)
        if p.returncode != 0:
            print("purs-jinja batch failed:", p.stderr or p.stdout, file=sys.stderr)
            sys.exit(1)

        with open(out_path, "r", encoding="utf-8") as f:
            purs_results = json.load(f)

    assert len(purs_results) == len(cases), (len(purs_results), len(cases))
    passed = 0
    failed = []
    for case, res in zip(cases, purs_results):
        expected = render_with_cpython(case)
        if not res.get("ok"):
            failed.append((case["id"], expected, f"ERROR: {res.get('error')}"))
        elif res["html"] != expected:
            failed.append((case["id"], expected, res["html"]))
        else:
            passed += 1

    print(f"Differential oracle vs CPython Jinja2 {jinja2.__version__}: {passed} / {len(cases)} exact byte-for-byte matches")
    if failed:
        for cid, exp, act in failed[:25]:
            print(f"  FAIL [{cid}]:")
            print(f"    expected: {exp!r}")
            print(f"    actual  : {act!r}")
        sys.exit(1)


if __name__ == "__main__":
    main()
