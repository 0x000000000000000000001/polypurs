import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { execFileSync } from "node:child_process";
import { createRequire } from "node:module";

const require = createRequire(import.meta.url);
const acorn = require(process.env.POLYPURS_JS_REFS ? `${process.env.POLYPURS_JS_REFS}/node_modules/acorn` : "acorn");

const VALID_CASES = [
  // 1. Empty, comments, whitespace, shebang
  ["empty", ""],
  ["whitespace_only", "   \n\t\r\n  "],
  ["comments_only", "// line\n/* block\nmulti */  \n"],
  ["unicode_spaces", "const\u00A0a\u2003=\u30001;"],

  // 2. Variable declarations
  ["var_decl_multi", "var a = 1, b, c = a + 2;"],
  ["let_const_decl", "let x = 10; const y = 20, z = x + y;"],
  ["let_asi", "let a = 1\nlet b = 2\nconst c = a + b"],

  // 3. Numbers & BigInt
  ["num_decimal_float", "const a = 0, b = 42, c = 3.14, d = .5, e = 1., f = 1e5, g = 2.5e-3, h = 1E+2;"],
  ["num_radices_sep", "const a = 0xFF_FF, b = 0b1010_0101, c = 0o7_5_5, d = 1_000_000.25_5e+1_0;"],
  ["num_bigint", "const a = 0n, b = 1_000_000n, c = 0xff_ffn, d = 0b1010_0101n, e = 0o7_7n;"],
  ["num_dot_method", "const s = 1..toString();"],

  // 4. Strings & escapes
  ["str_basic", "const a = 'hello', b = \"world\", c = '';"],
  ["str_escapes", "const s = 'a\\nb\\rc\\td\\be\\ff\\vg\\0\\\\\\'\\\"';"],
  ["str_hex_unicode", "const s = \"\\x41\\u0042\\u{1F600}café\";"],
  ["str_line_cont", "const s = 'hello \\\nworld \\\r\n!';"],

  // 5. Identifiers & contextual keywords
  ["ident_special", "const $foo = 1, _bar = 2, π = 3.14, 日本語 = 4;"],
  ["ident_unicode_esc", "const \\u0061 = 1, b\\u{63} = 2;"],
  ["ident_contextual", "const from = 1, as = 2, of = 3, get = 4, set = 5, async = 6, meta = 7, target = 8;"],

  // 6. Template literals
  ["tpl_simple", "const s = `hello world`;"],
  ["tpl_interp", "const s = `a=${1 + 2}, b=${foo(bar)}`;"],
  ["tpl_nested_3", "const s = `l1 ${a ? `l2 ${b ? `l3 ${c}` : 'x'}` : 'y'} end`;"],
  ["tpl_escapes_crlf", "const s = `line1\r\nline2\r\\n\\t\\u0041\\u{42}\\x43`;"],
  ["tpl_tagged", "const r = html`<div class=\"${cls}\">${body}</div>`;"],
  ["tpl_tagged_invalid_esc", "const r = String.raw`\\unicode\\xZZ\\1`;"],
  ["tpl_tagged_chain", "const r = fn`a``b`;"],

  // 7. RegExp vs Division
  ["div_chain", "const x = a / b / c;"],
  ["regex_basic", "const re = /abc\\/def/gi;"],
  ["regex_char_class", "const re = /[a/b]\\/c[\\]]+/dgimsuy;"],
  ["regex_starts_eq", "const re = /=foo=/g;"],
  ["regex_after_if", "if (a) /foo/g.test(b);"],
  ["regex_after_fn_decl", "function f() {} /foo/m.exec(s);"],
  ["div_after_fn_expr", "const x = (function f() {} / 2);"],
  ["div_after_keyword_prop", "const x = obj.return / 2 + obj.default / 3;"],
  ["regex_after_return", "function f() { return /foo/g; }"],
  ["div_after_postfix", "const x = a++ / 2;"],
  ["div_after_newline", "const x = a\n/ b / 2;"],
  ["regex_after_blocks", "try {} finally {} /a/i; while (false) {} /b/g; switch (x) {} /c/u;"],

  // 8. Binary, logical, precedence, parens
  ["prec_arith", "const x = 1 + 2 * 3 - 4 / 2 % 3;"],
  ["prec_exp_right", "const x = 2 ** 3 ** 2;"],
  ["prec_bitwise_shift", "const x = a | b ^ c & d << 1 >> 2 >>> 3;"],
  ["prec_rel_eq", "const x = a < b && c <= d || e > f && g >= h && i == j && k != l && m === n && o !== p;"],
  ["prec_in_instanceof", "const x = 'k' in obj && obj instanceof Foo;"],
  ["prec_nullish", "const x = a ?? b ?? c; const y = (a ?? b) && c; const z = a ?? (b || c);"],
  ["prec_parens_span", "const x = (a + b) * c; const y = ((a)) + b; (a + b);"],

  // 9. Unary & update
  ["unary_all", "const x = +a + -b + !c + ~d + (typeof e) + (void 0) + (delete o.k);"],
  ["update_pre_post", "let a = 1; ++a; --a; a++; a--;"],
  ["asi_before_plusplus", "let a = 1, b = 2\na\n++b"],

  // 10. Assignments
  ["assign_all_ops", "a = 1; a += 2; a -= 3; a *= 4; a /= 5; a %= 6; a **= 7; a <<= 1; a >>= 1; a >>>= 1; a &= 2; a ^= 3; a |= 4; a &&= 5; a ||= 6; a ??= 7;"],
  ["assign_right_assoc", "a = b = c = 42;"],

  // 11. Conditional & sequence
  ["cond_nested", "const x = a ? b : c ? d : e;"],
  ["cond_dot_number", "const x = a?.3:4;"],
  ["seq_expr", "const x = (1, 2, 3);"],

  // 12. Optional chaining
  ["opt_chain_deep", "const x = a?.b?.c(1)?.[0];"],
  ["opt_chain_parens", "const x = (a?.b).c; const y = (a)?.b;"],
  ["opt_chain_call_mix", "const x = fn?.(1, 2)?.bar.baz?.[k];"],

  // 13. Member, call, new
  ["member_keywords", "const x = obj.default + obj.class + obj.return + obj.await + obj.yield;"],
  ["call_spread_trail", "fn(a, ...b, c,);"],
  ["new_forms", "const a = new Foo; const b = new Foo(); const c = new Foo.Bar(1); const d = new (foo())(1); const e = new Foo().bar; const f = new new Foo()();"],
  ["new_target", "function F() { return new.target; }"],

  // 14. Arrays & Objects
  ["array_sparse_spread", "const a = [1, , , 4, ...b,];"],
  ["object_all_props", "const o = { a, b: 1, [c]: 2, 's': 3, 42: 4, m(x) { return x; }, get g() { return 1; }, set g(v) {}, async *ag() { yield await 1; }, ...rest, };"],
  ["object_keyword_methods", "const o = { async() {}, get() {}, set() {}, async: 1, get: 2, set: 3 };"],

  // 15. Functions, generators, async
  ["fn_decl_defaults_rest", "function f(a, b = 1, { c = 2 } = {}, ...rest) { return a + b + c; }"],
  ["fn_generator", "function* gen(xs) { yield; yield 1; yield* xs; }"],
  ["fn_async", "async function af(p) { return await p; }"],
  ["fn_expr_iife", "const x = (function named(a) { return a; })(1); const y = async function() { return await 1; };"],

  // 16. Arrow functions
  ["arrow_basic", "const a = () => 1; const b = x => x + 1; const c = (x, y) => x * y;"],
  ["arrow_obj_body", "const f = (a, b) => ({ a, b });"],
  ["arrow_block_body", "const f = (a, b = 1, ...rest) => { return a + b + rest.length; };"],
  ["arrow_destruct", "const f = ({ x, y = 2, a: [b, , c = 3], ...r }, [p = 1] = []) => x + y + b + c + p;"],
  ["arrow_async_forms", "const f = async x => await x; const g = async (a, b = 1) => await a + b; const h = async () => {};"],
  ["arrow_vs_async_call", "const r = async(x, y); const r2 = async(1, ...xs);"],
  ["arrow_curried_trail", "const f = (a,) => b => a + b;"],

  // 17. Destructuring
  ["destruct_assign", "[a, , b = 1, ...c] = arr; ({ a, b: c = 2, [k]: [d], ...rest } = obj);"],
  ["destruct_decl", "const { a: { b = [1, 2] } = {}, ...rest } = src; let [x, [y, z]] = pair;"],

  // 18. Classes (ES2022)
  ["class_full_es2022", "class A extends B { static x = 1; static { this.y = 2; } #p = 3; constructor(v) { super(v); this.#p = v; } get p() { return this.#p; } set p(v) { this.#p = v; } async *gen() { yield await this.#p; } [sym]() {} ; static method() {} }"],
  ["class_contextual_names", "class C { static() {} get() {} set() {} async() {} static = 1; get = 2; set = 3; async = 4; }"],
  ["class_expr_private_in", "const C = class { #x = 1; static has(o) { return #x in o; } };"],
  ["class_fields_asi", "class C {\n  a = 1\n  b = 2\n  c\n  m() {}\n}"],

  // 19. Control flow
  ["if_else_chain", "if (a) x = 1; else if (b) { x = 2; } else x = 3;"],
  ["while_dowhile", "while (a) a--; do { b++; } while (b < 5) c = 1; do x++; while (false);"],
  ["for_classic", "for (;;) break; for (let i = 0; i < 10; i++) sum += i; for (var j = 0, k = 1; j < k; j++, k--) {}"],
  ["for_in_of_await", "for (const k in obj) {} for (let [a, b] of pairs) {} for (x in o) {} for (x of xs) {} for await (const chunk of stream) {}"],
  ["for_in_ternary_init", "for (let x = a ? (b in c) : d; x < 10; x++) {}"],
  ["switch_full", "function f(x) { switch (x) { case 1: case 2: return 'a'; default: break; } }"],
  ["try_catch_finally", "try { throw new Error('x'); } catch (e) { log(e); } finally { done(); } try { ok(); } catch {}"],
  ["labels_break_cont", "outer: for (let i = 0; i < 5; i++) { inner: while (true) { if (i === 2) continue outer; break inner; } }"],
  ["return_asi_debugger", "function f() { return\n1; } debugger; ;"],

  // 20. ES Modules
  ["esm_imports", "import 'side'; import def from 'm1'; import * as ns from 'm2'; import { a, b as c, default as d, 'str-id' as s } from 'm3'; import def2, { x } from 'm4'; import def3, * as ns2 from 'm5';"],
  ["esm_dynamic_meta", "const mod = await import('./dyn.js'); const u = import.meta.url;"],
  ["esm_exports", "const lx = 1, ly = 2; export const x = 1; export let y = 2; export var z = 3; export function f() {} export async function af() {} export class C {} export { lx, ly as y2 }; export { a as 'b-c' } from 'm'; export * from 'm2'; export * as ns from 'm3';"],
  ["esm_export_default_expr", "export default 1 + 2;"],
  ["esm_export_default_fn", "export default function() {};"],
  ["esm_export_default_async_fn", "export default async function named() { return await 1; }"],
  ["esm_export_default_class", "export default class {};"],

  // 21. ASI block comment with newline & extra adversarial cases
  ["asi_block_comment_nl", "const a = 1 /*\n*/ const b = 2"],
  ["top_level_await", "const res = await fetch('/api'); export const data = await res.json();"],
  ["for_let_of_name", "for (const of of xs) { log(of); }"],
  ["async_prop_chain", "const v = obj.async(1); const w = async.foo();"],
  ["nested_arrow_defaults", "const fn = ({ a: { b = (c = 1) => c * 2 } = {} }, [x, , y = () => 3] = []) => b(x) + y();"],
  ["export_default_arrow", "export default async (req, res) => ({ ok: true, status: req?.status ?? 200 });"],
  ["computed_tpl_regex_keys", "const o = { [`k_${1}`]: /a\\/b/g, [a?.b ?? 'c']: 2 ** 3 ** 2 };"],
  ["unary_paren_exp", "const a = (-2) ** 3; const b = -(2 ** 3); const c = (++x) ** 2;"],
  ["switch_blocks_fallthrough", "function sw(k) { switch (k) { case 'a': { const x = 1; break; } case 'b': case 'c': return 2; default: return 0; } }"],
  ["regex_after_arrow_block", "const f = () => {}\n/foo/g.test(s);"],
  ["complex_module_integration", `
import EventEmitter, { once as waitOnce } from "node:events";
import * as util from "node:util";

export class HttpPool extends EventEmitter {
  static defaultTimeout = 5_000;
  static #instances = 0;
  static {
    this.defaultTimeout *= 2;
  }
  #queue = [];
  #active = 0;
  constructor(limit = 4, { retries = 3, backoff = (n) => 100 * 2 ** n } = {}) {
    super();
    this.limit = limit;
    this.retries = retries;
    this.backoff = backoff;
  }
  get size() { return this.#queue.length; }
  set limit(v) { this._limit = v ?? 1; }
  async *stream(urls) {
    for await (const url of urls) {
      const m = /^https?:\\/\\/([^/]+)(\\/.*)?$/i.exec(url);
      if (!m) continue;
      yield { host: m[1], path: m[2] ?? "/", tag: \`req:\${++this.#active}\` };
    }
  }
  async run(task, ...args) {
    let attempt = 0;
    retry: while (attempt <= this.retries) {
      try {
        return await task?.(...args);
      } catch (err) {
        if (++attempt > this.retries) throw err;
        continue retry;
      } finally {
        this.#active = Math.max(0, this.#active - 1);
      }
    }
  }
}

export default async function createPool(opts) {
  const pool = new HttpPool(opts?.limit, opts);
  const { size, _limit = 4 } = pool;
  return { pool, ratio: size / (_limit || 1), meta: import.meta.url };
}
`],
];

const ERROR_CASES = [
  ["err_top_return", "return 1;"],
  ["err_unterm_str", "const s = 'hello;"],
  ["err_unterm_comment", "/* unterminated"],
  ["err_unterm_regex", "const r = /abc\n;"],
  ["err_unterm_tpl", "const t = `abc ${1"],
  ["err_double_under", "const n = 1__0;"],
  ["err_zero_under", "const n = 0_1;"],
  ["err_nullish_mix_right", "const x = a ?? b && c;"],
  ["err_nullish_mix_left", "const x = a || b ?? c;"],
  ["err_unary_exp", "const x = -2 ** 3;"],
  ["err_throw_nl", "throw\n1;"],
  ["err_with_module", "with (obj) {}"],
  ["err_bad_const", "const = 1;"],
];

function canonicalizeAcorn(node) {
  if (node === null || node === undefined) return null;
  if (Array.isArray(node)) return node.map(canonicalizeAcorn);
  if (typeof node !== "object") return node;
  const out = {};
  const keys = Object.keys(node).sort();
  for (const k of keys) {
    if (k === "value" && node.type === "Literal" && (node.regex || node.bigint !== undefined)) {
      out[k] = null;
    } else {
      out[k] = canonicalizeAcorn(node[k]);
    }
  }
  return out;
}

function canonicalizePurs(node) {
  if (node === null || node === undefined) return null;
  if (Array.isArray(node)) return node.map(canonicalizePurs);
  if (typeof node !== "object") return node;
  const out = {};
  for (const k of Object.keys(node).sort()) {
    out[k] = canonicalizePurs(node[k]);
  }
  return out;
}

function findFirstDiff(a, b, p = "$") {
  if (a === b) return null;
  if (typeof a !== typeof b || a === null || b === null) {
    return `${p}: acorn=${JSON.stringify(a)} vs purs=${JSON.stringify(b)}`;
  }
  if (Array.isArray(a) !== Array.isArray(b)) {
    return `${p}: array mismatch`;
  }
  if (Array.isArray(a)) {
    if (a.length !== b.length) return `${p}.length: acorn=${a.length} vs purs=${b.length}`;
    for (let i = 0; i < a.length; i++) {
      const d = findFirstDiff(a[i], b[i], `${p}[${i}]`);
      if (d) return d;
    }
    return null;
  }
  if (typeof a === "object") {
    const ka = Object.keys(a).sort();
    const kb = Object.keys(b).sort();
    if (JSON.stringify(ka) !== JSON.stringify(kb)) {
      return `${p} keys: acorn=${JSON.stringify(ka)} vs purs=${JSON.stringify(kb)}`;
    }
    for (const k of ka) {
      const d = findFirstDiff(a[k], b[k], `${p}.${k}`);
      if (d) return d;
    }
    return null;
  }
  return `${p}: acorn=${JSON.stringify(a)} vs purs=${JSON.stringify(b)}`;
}

// Runner mode: argv[2] can be a binary path, or "node-entry:<mjsPath>", or default spago output
const runnerSpec = process.argv[2] || "spago";
const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "purs-acorn-diff-"));
const manifestLines = [];
const allCases = [...VALID_CASES.map(([n, s]) => [n, s, true]), ...ERROR_CASES.map(([n, s]) => [n, s, false])];

for (let i = 0; i < allCases.length; i++) {
  const [name, src] = allCases[i];
  const inPath = path.join(tmpDir, `${i}_${name}.js`);
  const outPath = path.join(tmpDir, `${i}_${name}.out`);
  fs.writeFileSync(inPath, src, "utf8");
  manifestLines.push(`${inPath}\t${outPath}`);
}
const manifestPath = path.join(tmpDir, "manifest.tsv");
fs.writeFileSync(manifestPath, manifestLines.join("\n") + "\n", "utf8");

if (runnerSpec === "spago") {
  execFileSync("node", ["-e", 'import("./output/Main/index.js").then(m => m.main())', "batch", manifestPath], {
    cwd: new URL("..", import.meta.url).pathname,
    stdio: "pipe",
  });
} else if (runnerSpec.endsWith(".mjs") || runnerSpec.endsWith(".js")) {
  execFileSync("node", [runnerSpec, "batch", manifestPath], { stdio: "pipe" });
} else {
  execFileSync(runnerSpec, ["batch", manifestPath], { stdio: "pipe" });
}

let passed = 0;
let failed = 0;
for (let i = 0; i < allCases.length; i++) {
  const [name, src, expectValid] = allCases[i];
  const outPath = path.join(tmpDir, `${i}_${name}.out`);
  const pursRaw = fs.readFileSync(outPath, "utf8");

  if (expectValid) {
    let acornAst;
    try {
      acornAst = acorn.parse(src, { ecmaVersion: 2022, sourceType: "module" });
    } catch (e) {
      console.error(`[HARNESS BUG] acorn failed on valid case ${name}: ${e.message}`);
      failed++;
      continue;
    }
    if (pursRaw.startsWith("ERR\t")) {
      console.error(`[FAIL] ${name}: purs-acorn returned error: ${pursRaw}`);
      failed++;
      continue;
    }
    let pursAst;
    try {
      pursAst = JSON.parse(pursRaw);
    } catch (e) {
      console.error(`[FAIL] ${name}: invalid JSON from purs-acorn: ${e.message}\n${pursRaw.slice(0, 300)}`);
      failed++;
      continue;
    }
    const ca = canonicalizeAcorn(acornAst);
    const cp = canonicalizePurs(pursAst);
    const diff = findFirstDiff(ca, cp);
    if (diff) {
      console.error(`[DIFF] ${name}: ${diff}`);
      failed++;
    } else {
      passed++;
    }
  } else {
    let acornThrew = false;
    try {
      acorn.parse(src, { ecmaVersion: 2022, sourceType: "module" });
    } catch {
      acornThrew = true;
    }
    const pursErrored = pursRaw.startsWith("ERR\t");
    if (!acornThrew) {
      console.error(`[HARNESS BUG] acorn did NOT reject error case ${name}`);
      failed++;
    } else if (!pursErrored) {
      console.error(`[FAIL] ${name}: purs-acorn accepted invalid JS!`);
      failed++;
    } else {
      passed++;
    }
  }
}

fs.rmSync(tmpDir, { recursive: true, force: true });
console.log(`DIFF_ORACLE (${runnerSpec}): ${passed}/${allCases.length} passed, ${failed} failed (valid=${VALID_CASES.length}, error=${ERROR_CASES.length})`);
if (failed > 0) process.exit(1);
