#!/usr/bin/env python3
"""
Differential oracle comparing purs-black against real CPython black 25.11.0
across 80+ diverse Python 3 test cases. Verifies 100% BYTE-FOR-BYTE identical output.
"""

import json
import os
import subprocess
import sys
import tempfile

PY_PKGS = os.environ.get("POLYPURS_PY_PKGS", "")
if os.path.isdir(PY_PKGS) and PY_PKGS not in sys.path:
    sys.path.insert(0, PY_PKGS)

import black


def build_cases():
    cases = []

    def add(cid, code, line_length=88):
        cases.append((cid, line_length, code))

    # --- 1. Empty / trivial / comments ---
    add("001_empty", "")
    add("002_ws_only", "   \n\n  \n")
    add("003_comment_only", "# hello\n")
    add("004_comment_spacing", "#\n#a\n#  two spaces\n#!bang\n#:colon\n#'quote\n#;semi\n##hash\n# type: ignore\nx=1#tight\ny = 2 #one\nz = 3   # three\n")
    add("005_comments_eof", "x = 1\n# eof comment\n")

    # --- 2. Quote & string prefix normalization ---
    add("006_quotes_basic", "a = 'hello'\nb = \"world\"\nc = 'has \"double\"'\nd = \"has 'single'\"\n")
    add("007_quotes_escapes", "a = 'a\\'b'\nb = \"a\\\"b\"\nc = 'a\\\"b'\nd = \"a\\'b\"\ne = 'a\\'b\"c'\nf = \"a\\\"b'c\"\ng = 'it\\'s \"quoted\"'\n")
    add("008_string_prefixes", "a = r'abc'\nb = R'abc'\nc = f'x={1}'\nd = F'x={1}'\ne = b'bytes'\nf = B'bytes'\ng = u'uni'\nh = U'uni'\ni = rb'rb'\nj = br'br'\nk = RB'RB'\nl = BR'BR'\nm = fr'fr'\nn = rf'rf'\no = FR'FR'\np = fR'fR'\n")
    add("009_raw_quotes", "a = r'a\"b'\nb = r'a\\\"b'\nc = r'a\\'b'\n")
    add("010_triple_quotes", "a = '''hello'''\nb = '''a \"b\" c'''\nc = '''\"hello'''\nd = '''hello\"'''\ne = '''a \"\"\" b'''\nf = \"\"\"hello'\"\"\"\ng = r'''raw'''\n")
    add("011_fstrings", "a = f'hello {name}'\nb = f'hello {d[\"key\"]}'\nc = f\"hello {d['key']}\"\nd = f'val={len(items)!r}'\n")
    add("012_implicit_str_concat", "s = 'hello ' 'world'\n")

    # --- 3. Numeric literals ---
    add("013_numbers_bases", "a = 0xff\nb = 0XFF\nc = 0xAbCd\nd = 0B1010\ne = 0O77\nf = 1_000_000\n")
    add("014_numbers_floats", "a = .5\nb = 5.\nc = 1E10\nd = 1.0e+5\ne = 1e-5\nf = 1.e5\ng = .5e2\nh = 1_000.5_0\ni = 1J\n")

    # --- 4. Operators, spacing, slices, power ---
    add("015_assign_spacing", "x=1\ny:int=2\nz:int\na=b=c=0\nx+=1\nx//=2\nx**=3\nx@=y\nx<<=1\n")
    add("016_power_unary", "a = 2 ** 3\nb = -2 ** 3\nc = -x ** 2\nd = a.b ** 2\ne = f() ** 2\nf = x[0] ** 2\ng = (a + b) ** 2\nh = 2 ** -3\ni = (-2) ** 3\nj = 2 ** 3 ** 4\nk = ~x\nl = +1\nm = -1\n")
    add("017_slices", "a = x[1:2]\nb = x[1+1:2]\nc = x[1:2:3]\nd = x[1+1:2*2:3]\ne = x[::-1]\nf = x[a+1:]\ng = x[:b+1]\nh = x[a():b()]\ni = x[1:-1]\nj = x[-1:-2]\nk = x[a.b:c.d]\nl = x[1:a[0]]\nm = arr[1:2, 3+1:4, :]\n")
    add("018_bool_cmp_ops", "a = x is not None\nb = y not in items\nc = not x and y or z\nd = 1 < x <= 10 == y != z\n")
    add("019_empty_collections", "a = [ ]\nb = { }\nc = ( )\nd = f( )\ne = d[1, 2]\nf = d[(1, 2)]\n")
    add("020_unpack_star", "a, *b, c = items\ns = {*s1, *s2}\nd = {**d1, 'k': 1, **d2}\nf(*args, **kwargs)\nf(*[1, 2], **{'a': 1})\n")
    add("021_lambda_walrus", "f = lambda: 42\ng = lambda x, y=1, *a, **k: x + y\nif (n := len(items)) > 10:\n    print(n)\n")
    add("022_redundant_parens", "x = (1 + 2)\ny = (a)\nz = (1, 2)\nw = ()\nif (a == 1):\n    pass\nif (\n    a == 1\n    and b == 2\n):\n    pass\ndef f():\n    return (x)\ndef g():\n    return (1, 2)\n")

    # --- 5. Blank lines ---
    add("023_bl_top_level", "import os\nimport sys\nx = 1\ndef f():\n    pass\ndef g():\n    pass\nclass A:\n    def m1(self):\n        pass\n    def m2(self):\n        pass\ny = 2\n")
    add("024_bl_user_clamping", "a = 1\n\nb = 2\n\n\n\nc = 3\ndef f():\n    x = 1\n\n\n\n    y = 2\n")
    add("025_bl_class_body", "class A:\n    \"\"\"Doc.\"\"\"\n    x = 1\n    y = 2\n    def m1(self):\n        def inner():\n            pass\n        return inner()\n    @property\n    def m2(self):\n        return self.x\n")
    add("026_bl_docstrings", "\"\"\"Module doc.\"\"\"\nimport os\ndef f():\n    \"\"\"Func doc.\"\"\"\n    return 1\ndef g():\n    \"\"\"Func doc.\"\"\"\n\n    return 2\nclass Empty:\n    \"\"\"Class doc.\"\"\"\nclass PassClass:\n    \"\"\"Class doc.\"\"\"\n    pass\n")
    add("027_bl_comments_attached", "import os\n# comment for code\nx = 1\n# comment for f\ndef f():\n    pass\n# comment for g\ndef g():\n    pass\n")
    add("028_bl_decorators", "x = 1\n@dec1\n@dec2(a=1, b=2)\ndef f():\n    pass\nclass C:\n    a = 1\n    @staticmethod\n    def m():\n        pass\n")
    add("029_bl_control_and_def", "if True:\n    x = 1\ndef f():\n    pass\nif False:\n    y = 2\n")
    add("030_bl_nested_defs", "def outer():\n    def a():\n        pass\n    def b():\n        pass\n    return a, b\n")
    add("031_stubs", "def stub1(x: int) -> int: ...\ndef stub2(y: str) -> str:\n    ...\nclass Proto:\n    def m1(self) -> None: ...\n    def m2(self) -> int: ...\n")

    # --- 6. Functions, classes, parameters, decorators ---
    add("032_def_params_basic", "def f(a=1,b:int=2,*args:str,**kwargs:int)->None:\n    pass\ndef g(a:int,b:int=1,/,c:int=2,*,d:int=3)->int:\n    return a+b+c+d\n")
    add("033_class_empty_parens", "class Foo():\n    pass\nclass Bar(Base):\n    pass\n")
    add("034_inline_suites", "def f(x): return x + 1\nif x > 0: return x\nclass Empty: pass\ndef noop(): pass\n")
    add("035_semicolons", "x = 1; y = 2; z = 3\n")
    add("036_docstring_multiline", "def f():\n    '''\n      Line 1.\n        Line 2.\n      Line 3.\n    '''\n    return 1\ndef g():\n    \"\"\"Summary line.\n\n      Indented detail.\n    \"\"\"\n    return 2\n")

    # --- 7. Imports ---
    add("037_imports_basic", "import os, sys as system\nfrom foo.bar import a, b, c\nfrom foo.bar import (a, b, c)\nfrom . import local_mod\nfrom ..pkg.sub import item as alias\nfrom pkg import *\n")
    add("038_imports_magic_comma", "from foo.bar import a, b, c,\nfrom foo.bar import (x, y,)\n")
    add("039_imports_long", "from some.deeply.nested.package.module import FirstLongClass as First, SecondLongClass as Second, ThirdLongClass\n")
    add("040_imports_single_long", "from some.very.long.module.path.name import extremely_long_imported_symbol_name_here_1234\n")

    # --- 8. Magic trailing comma & bracket splitting ---
    add("041_magic_comma_collections", "x = [1, 2, 3,]\ny = [1, 2, 3]\nz = f(1, 2,)\nw = (1,)\nt = (1, 2,)\nd = {'a': 1,}\ns = {1, 2,}\n")
    add("042_magic_comma_single_call", "result = my_function(\n    a,\n)\n")
    add("043_call_wrap_one_line", "result = compute_something(first_argument, second_argument, third_argument, fourth_argument, fifth_argument)\n")
    add("044_call_explode_multi", "result = compute_something(first_very_long_argument, second_very_long_argument, third_very_long_argument, fourth_very_long_argument)\n")
    add("045_call_single_long_arg", "result = compute_something(some_really_long_argument_name_that_exceeds_eighty_eight_characters_all_by_itself)\n")
    add("046_call_nested_dict_fit", "response = send_request('POST', '/api/v1/items', {'alpha': 1, 'beta': 2, 'gamma': 3, 'delta': 4})\n")
    add("047_call_nested_list_split", "result = my_function('alpha', ['one_long_string', 'two_long_string', 'three_long_string', 'four_long_string'])\n")
    add("048_call_hug_list_very_long", "result = process_data(['alpha_long_string_1', 'beta_long_string_2', 'gamma_long_string_3', 'delta_long_string_4', 'epsilon_long_string_5'])\n")
    add("049_call_hug_dict_very_long", "result = process_data({'alpha_key_name': 'alpha_value_1', 'beta_key_name': 'beta_value_2', 'gamma_key_name': 'gamma_value_3', 'delta_key_name': 'delta_value_4'})\n")
    add("050_call_nested_call_long", "result = outer_call(inner_call(first_very_long_arg, second_very_long_arg, third_very_long_arg, fourth_very_long_arg))\n")
    add("051_call_kwargs_long", "resp = api_client.send_request(endpoint='/v1/analytics/query', timeout=30, payload={'start': '2026-01-01', 'end': '2026-12-31'})\n")
    add("052_list_dict_set_tuple_long", "items = ['first_item_name', 'second_item_name', 'third_item_name', 'fourth_item_name', 'fifth_item_name']\nconfig = {'database_host': 'localhost', 'database_port': 5432, 'database_name': 'analytics', 'pool_size': 16}\ntags = {'production', 'high-priority', 'customer-facing', 'requires-review', 'backend-service'}\ntup = ('first_tuple_element', 'second_tuple_element', 'third_tuple_element', 'fourth_tuple_element')\n")
    add("053_dict_nested_list", "data = {'users': [{'name': 'Alice', 'email': 'alice@example.com'}, {'name': 'Bob', 'email': 'bob@example.com'}]}\n")
    add("054_dict_single_long_list", "d = {'very_long_key_name_here': ['first_element_value', 'second_element_value', 'third_element_value', 'fourth_element_value']}\n")
    add("055_dict_colon_call", "mapping = {\n    'a_very_long_dictionary_key_name_here': some_function_call(first_arg, second_arg, third_arg),\n}\n")

    # --- 9. Long defs, classes, decorators, assigns ---
    add("056_long_def_no_star", "def process_records(records: list[dict[str, int]], threshold: float = 0.5, strict: bool = True, max_items: int = 100) -> list[int]:\n    return []\n")
    add("057_long_def_star_no_36", "def process_records(records: list[dict[str, int]], threshold: float = 0.5, *, strict: bool = True, max_items: int = 100) -> list[int]:\n    return []\n")
    add("058_long_def_star_with_36", "tag = f'{1}'\ndef process_records(records: list[dict[str, int]], threshold: float = 0.5, *, strict: bool = True, max_items: int = 100) -> list[int]:\n    return []\n")
    add("059_long_def_return", "def calculate_something(first_param: int, second_param: str) -> dict[str, list[tuple[int, str]]]:\n    return {}\n")
    add("060_long_class_bases", "class VeryLongServiceController(BaseHttpController, AuthenticationMixin, LoggingMixin, MetricsMixin):\n    pass\n")
    add("061_long_decorator", "@register_handler(route='/api/v2/analytics/reports', methods=['GET', 'POST'], auth_required=True)\ndef handle_report():\n    pass\n")
    add("062_long_assign_call", "very_long_result_variable_name = some_module.compute_metric(first_arg, second_arg, third_arg)\n")
    add("063_long_ann_assign", "very_long_variable_name: dict[str, list[tuple[int, str, float]]] = build_initial_mapping()\n")

    # --- 10. Binary ops, boolean ops, ternary, method chains, strings ---
    add("064_long_add", "total = first_very_long_variable + second_very_long_variable + third_very_long_variable + fourth_very_long_variable\n")
    add("065_long_arith_prec", "value = first_long_term * second_long_term + third_long_term * fourth_long_term + fifth_long_term\n")
    add("066_long_bool", "is_valid = user.is_active and user.has_permission('write') and not user.is_suspended and request.is_secure\n")
    add("067_long_cmp_or", "matched = first_long_identifier == second_long_identifier or third_long_identifier != fourth_long_identifier\n")
    add("068_long_ternary", "val = very_long_true_branch_expression if some_very_long_condition_check else very_long_false_branch_expression\n")
    add("069_long_str_add", "message = 'This is a very long first part of the string ' + 'and this is the second part of the string'\n")
    add("070_long_implicit_str", "message = ('first very long line of text here ' 'second very long line of text here ' 'third line')\n")
    add("071_long_method_chain", "result = builder.with_host('localhost').with_port(8080).with_timeout(30).with_retries(5).build()\n")
    add("072_long_method_chain_args", "x = some_object.first_method(arg1, arg2).second_method(arg3, arg4).third_method(arg5, arg6)\n")
    add("073_short_method_chain", "out = fetch_users(active=True).filter(role='admin').order_by('created_at').limit(50)\n")

    # --- 11. Comprehensions ---
    add("074_comp_short", "a = [x * 2 for x in items if x > 0]\nb = {k: v for k, v in items if v > 0}\nc = (x for x in items)\nd = sum(x for x in items)\n")
    add("075_comp_long_list", "b = [very_long_item_expression for very_long_item_expression in very_long_iterable_source if very_long_item_expression > 0]\n")
    add("076_comp_long_dict", "long_d = {long_key_name: long_value_expression for long_key_name, long_value_expression in very_long_items_source if long_value_expression > 0}\n")
    add("077_comp_long_multi_for", "pairs = [(first_elem, second_elem) for first_elem in first_source_list for second_elem in second_source_list if first_elem != second_elem]\n")

    # --- 12. Control flow & long headers ---
    add("078_control_basic", "if a == 1 and b == 2:\n    x = 1\nelif a == 3:\n    x = 2\nelse:\n    x = 3\nfor k, v in items:\n    process(k, v)\nwhile running:\n    tick()\n")
    add("079_try_except", "try:\n    do_thing()\nexcept (ValueError, KeyError) as exc:\n    handle(exc)\nexcept Exception:\n    raise\nelse:\n    ok()\nfinally:\n    cleanup()\n")
    add("080_async_yield_raise", "async def fetch(urls):\n    async with session.get(urls[0]) as resp:\n        async for chunk in resp.iter_chunks():\n            yield await process(chunk)\ndef gen(xs):\n    yield from xs\n    raise ValueError('bad') from None\n")
    add("081_assert_del_global", "def f():\n    global a, b\n    nonlocal c\n    assert x > 0, 'must be positive'\n    del d[0], e.x\n")
    add("082_long_if_elif_while", "if first_long_condition and second_long_condition and third_long_condition and fourth_long_condition:\n    do_something()\nelif first_long_condition_check and second_long_condition_check and third_long_condition_check:\n    pass\nwhile first_long_condition_check and second_long_condition_check and third_long_condition_check:\n    step()\n")
    add("083_long_for_with", "for item_key, item_value in some_very_long_collection_name.get_all_entries_for_processing():\n    process(item_key, item_value)\nwith open(very_long_input_file_path, 'r') as infile, open(very_long_output_file_path, 'w') as outfile:\n    outfile.write(infile.read())\nwith (\n    open('a') as f1,\n    open('b') as f2,\n):\n    pass\n")
    add("084_long_return_assert", "def f():\n    return first_very_long_value + second_very_long_value + third_very_long_value + fourth_very_long_value\ndef g():\n    return first_very_long_value, second_very_long_value, third_very_long_value, fourth_very_long_value\ndef h():\n    return ['first_very_long_element', 'second_very_long_element', 'third_very_long_element', 'fourth_very_long_element']\nassert some_very_long_expression_that_must_be_true, 'this is a very long error message string for assertion'\n")

    # --- 13. Comments inside structures & blocks ---
    add("085_comments_blocks", "# top comment\nimport os  # inline\ndef foo(x):  # def comment\n    # body comment\n    if cond_a:  # positive\n        x = 1\n        # trailing in if\n    # comment before elif\n    elif cond_b:\n        x = 2\n    # comment before else\n    else:\n        x = 3\n    return x\n")
    add("086_comments_inside_brackets", "items = [\n    # first group\n    'a',\n    'b',  # inline b\n    # second group\n    'c',\n]\nresult = my_function(\n    a,  # first\n    b,\n)\n")

    # --- 14. Custom line lengths ---
    add("087_line_len_40", "result = compute(alpha_one, beta_two, gamma_three)\n", line_length=40)
    add("088_line_len_60", "def fn(first_arg: int, second_arg: str, third_arg: float) -> bool:\n    return first_arg > 0 and len(second_arg) > 0\n", line_length=60)
    add("089_line_len_100", "result = compute_something(first_argument, second_argument, third_argument, fourth_argument, fifth_argument)\n", line_length=100)

    # --- 15. Extra real-world stress cases ---
    add("090_union_types", "def parse(raw: str | bytes | None, fallback: int | float = 0) -> dict[str, int | str] | None:\n    return None\n")
    add("091_line_continuation", "total = 1 + \\\n    2 + \\\n    3\n")
    add("092_unicode_idents_strings", "café = 'naïve résumé 日本語'\ngreeting = f'Bonjour {café}!'\n")
    add("093_crlf_input", "import os\r\n\r\ndef greet(name: str) -> str:\r\n    return f'hi {name}'\r\n")
    add("094_bitwise_shifts", "mask = (flags & 0xff) | ((shift << 4) ^ (other >> 2)) & ~0x0f\n")
    add("095_for_while_else", "for x in items:\n    if x == target:\n        break\nelse:\n    found = False\nwhile count > 0:\n    count -= 1\nelse:\n    done = True\n")
    add("096_set_and_gen_comp", "s = {x.strip().lower() for x in names if x.strip()}\ng = (item.value for item in records if item.active)\ntotal = sum(item.amount * item.quantity for item in order.lines if item.taxable)\n")
    add("097_nested_try_comments", "try:\n    # attempt primary\n    res = primary()\n# handle lookup error\nexcept KeyError as err:\n    res = fallback(err)\n# always cleanup\nfinally:\n    release()\n")
    add("098_trailing_comment_in_brackets", "config = {\n    'host': 'localhost',\n    'port': 8080,\n    # trailing comment inside dict\n}\n")
    add("099_def_comments_in_params", "def connect(\n    host: str,  # server hostname\n    port: int = 5432,\n    # timeout settings\n    timeout: float = 30.0,\n) -> bool:\n    return True\n")
    add("100_imports_with_comments", "from myapp.services import (\n    # core services\n    AuthService,\n    BillingService,  # payments\n    NotificationService,\n)\n")
    add("101_nested_classes_and_methods", "class Outer:\n    \"\"\"Outer doc.\"\"\"\n    class Inner:\n        def helper(self, x: int) -> int:\n            return x * 2\n    def run(self) -> int:\n        return self.Inner().helper(21)\n")
    add("102_complex_subscript_and_attr", "val = response['data']['items'][0].attributes['score']\nmatrix_slice = grid[row_start + 1 : row_end - 1, col_start : col_end + 1]\n")
    add("103_decorator_multiline_call", "@app.route('/api/v1/orders', methods=['GET', 'POST', 'PUT', 'DELETE'], strict_slashes=False)\n@require_auth(roles=['admin', 'operator'], audit=True)\nasync def handle_orders(request: Request, db: Session) -> Response:\n    return await db.fetch_all()\n")
    add("104_idempotence_nested_dicts", "payload = {'meta': {'version': 2, 'tags': ['alpha', 'beta', 'gamma']}, 'entries': [{'id': 1, 'label': 'first_entry_label', 'active': True}, {'id': 2, 'label': 'second_entry_label', 'active': False}]}\n")
    add("105_deep_arith_chain", "score = (alpha_weight * alpha_metric + beta_weight * beta_metric + gamma_weight * gamma_metric + delta_weight * delta_metric)\n")

    return cases


def main():
    purs_cmd = sys.argv[1:]
    if not purs_cmd:
        purs_cmd = ["node", "-e", 'import("./output/Main/index.js").then(m => m.main())', "--"]

    cases = build_cases()
    with tempfile.TemporaryDirectory() as td:
        in_path = os.path.join(td, "cases.txt")
        out_path = os.path.join(td, "results.json")
        with open(in_path, "w", encoding="utf-8") as f:
            for cid, ll, code in cases:
                f.write(f"{cid}\t{ll}\n")
                f.write(json.dumps(code) + "\n")

        subprocess.run(purs_cmd + ["batch", in_path, out_path], check=True)
        with open(out_path, "r", encoding="utf-8") as f:
            results = json.load(f)

    res_map = {r["id"]: r for r in results}
    passed = 0
    failed = 0
    for cid, ll, code in cases:
        expected = black.format_str(code, mode=black.Mode(line_length=ll))
        r = res_map.get(cid)
        if not r or not r.get("ok"):
            err = r.get("error") if r else "missing result"
            print(f"FAIL [{cid}]: purs-black error: {err}")
            failed += 1
            continue
        actual = r["out"]
        if actual == expected:
            passed += 1
        else:
            failed += 1
            print(f"FAIL [{cid}] (line_length={ll}):")
            print(f"  EXPECTED:\n{expected!r}")
            print(f"  ACTUAL  :\n{actual!r}")

    print(f"\nDifferential oracle vs CPython black {black.__version__}: {passed}/{len(cases)} exact byte-for-byte matches ({failed} failed)")
    if failed > 0:
        sys.exit(1)


if __name__ == "__main__":
    main()
