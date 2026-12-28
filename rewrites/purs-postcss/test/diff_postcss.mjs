#!/usr/bin/env node
// Differential oracle comparing real Node `postcss` against `purs-postcss`
// (purjs / gopurs / purust binaries) on 65+ diverse CSS fixtures and malformed CSS error cases.
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { execFileSync } from "node:child_process";
import { createRequire } from "node:module";

const require = createRequire(import.meta.url);
const postcss = require(process.env.POLYPURS_JS_REFS ? `${process.env.POLYPURS_JS_REFS}/node_modules/postcss` : "postcss");

const PREFIX_PROPS = new Set(["user-select", "backdrop-filter", "appearance"]);

function applyNodeBenchTransform(root) {
  function visit(container) {
    const nodes = container.nodes;
    if (!nodes) return;
    let checked = false;
    let hasUS = false, hasBF = false, hasAP = false;
    for (let i = 0; i < nodes.length; i++) {
      const node = nodes[i];
      if (node.type === "comment") {
        node.remove();
        i--;
      } else if (node.type === "decl") {
        if (node.important) delete node.raws.important;
        if (PREFIX_PROPS.has(node.prop)) {
          if (!checked) {
            checked = true;
            for (const sib of nodes) {
              if (sib.type === "decl") {
                if (sib.prop === "-webkit-user-select") hasUS = true;
                else if (sib.prop === "-webkit-backdrop-filter") hasBF = true;
                else if (sib.prop === "-webkit-appearance") hasAP = true;
              }
            }
          }
          let need = false;
          if (node.prop === "user-select" && !hasUS) { hasUS = true; need = true; }
          else if (node.prop === "backdrop-filter" && !hasBF) { hasBF = true; need = true; }
          else if (node.prop === "appearance" && !hasAP) { hasAP = true; need = true; }
          if (need) {
            node.cloneBefore({ prop: "-webkit-" + node.prop });
            i++;
          }
        }
      } else if (node.type === "rule") {
        visit(node);
      } else if (node.type === "atrule" && node.nodes) {
        visit(node);
      }
    }
  }
  visit(root);
  return root.toString();
}

const VALID_FIXTURES = [
  ["01_empty", ""],
  ["02_spaces_only", "   \n\t\r\n  "],
  ["03_single_rule", "a { color: red; }"],
  ["04_no_trailing_semi", "a { color: red }"],
  ["05_multiline_rule", "body {\n  margin: 0;\n  padding: 0;\n  font-size: 16px;\n}\n"],
  ["06_empty_rule", "div {}"],
  ["07_empty_rule_ws", "div {   \n\t }"],
  ["08_nameless_rule", "{ color: green; }"],
  ["09_free_semicolon", "a { color: red; };"],
  ["10_free_semicolon_spaced", "a { color: red; }   ;\n;"],
  ["11_leading_semicolons", ";;; a { color: blue; }"],
  ["12_comment_only", "/* standalone comment */"],
  ["13_empty_comment", "/**/"],
  ["14_ws_comment", "/*   \n\t  */"],
  ["15_multiline_comment", "/*\n * License header\n * line 2\n */\n.a { color: red; }\n"],
  ["16_comment_inside_rule", ".a {\n  /* top */\n  color: red;\n  /* bottom */\n}"],
  ["17_comment_after_last_decl_no_semi", ".a { color: red /* tail */ }"],
  ["18_comment_in_selector", "a /* mid */ b { color: red; }"],
  ["19_comment_after_comma_sel", "a, /* second */ b, /* third */ c { color: red; }"],
  ["20_comment_tight_in_sel", "a/*x*/b { color: red; }"],
  ["21_comment_in_decl_between", "a { color /* c */ : /* d */ red; }"],
  ["22_comment_in_decl_value", "a { margin: 1px /* top */ 2px /* right */ 3px; }"],
  ["23_comment_tight_in_value", "a { margin: 1px/*x*/2px; }"],
  ["24_important_standard", "a { color: red !important; }"],
  ["25_important_upper", "a { color: red !IMPORTANT; }"],
  ["26_important_mixed", "a { color: red !ImPoRtAnT; }"],
  ["27_important_no_space", "a { color: red!important; }"],
  ["28_important_split_space", "a { color: red ! important; }"],
  ["29_important_split_comment", "a { color: red ! /* why */ important; }"],
  ["30_important_trailing_space", "a { color: red !important   ; }"],
  ["31_important_trailing_comment", "a { color: red !important /* c */ ; }"],
  ["32_ie_hacks", "a { _color: red; *display: inline; *zoom: 1; }"],
  ["33_custom_props_basic", ":root { --primary: #3b82f6; --gap: 1rem; }"],
  ["34_custom_props_empty", ":root { --empty: ; --also:; }"],
  ["35_custom_props_whitespace", ":root { --sp:   hello world   ; }"],
  ["36_custom_props_braces", ":root { --theme: { color: red; background: blue; }; }"],
  ["37_custom_props_comment_sibling", ":root { --a: 1 /* c */ }\n:root { --b: 2; /* c */ }"],
  ["38_custom_props_star_hack", ":root { *--not-custom: 1 /* c */ }"],
  ["39_charset", "@charset \"UTF-8\";\n@charset 'ISO-8859-1';\n"],
  ["40_import_url", "@import url(\"theme.css\") screen and (min-width: 400px);\n@import url(print.css) print;"],
  ["41_atrule_eof_no_semi", "@import \"a.css\""],
  ["42_atrule_eof_spaces", "@import \"a.css\"   \n"],
  ["43_atrule_bare_eof", "@charset   "],
  ["44_atrule_comment_aftername", "@media /* c */ screen and (color) { a { color: red; } }"],
  ["45_atrule_no_space_paren", "@media(min-width:600px){.a{display:flex}}"],
  ["46_atrule_inside_block_no_semi", "@media all { @import \"x.css\" }"],
  ["47_atrule_inside_block_with_comment", "@media all { @import \"x.css\" /* c */ }"],
  ["48_keyframes", "@keyframes fade-in {\n  0%, 10% { opacity: 0; transform: translateY(8px); }\n  100% { opacity: 1; transform: translateY(0); }\n}"],
  ["49_supports_nested", "@supports (display: grid) and (not (gap: 1px)) {\n  @media (prefers-color-scheme: dark) {\n    .grid { display: grid; gap: 1rem; }\n  }\n}"],
  ["50_layer", "@layer reset, base, components, utilities;\n@layer utilities {\n  .p-4 { padding: 1rem; }\n}"],
  ["51_container_query", "@container sidebar (min-width: 400px) {\n  .card { display: grid; grid-template-columns: 1fr 2fr; }\n}"],
  ["52_css_nesting", ".card {\n  padding: 1rem;\n  & > .title {\n    font-weight: 700;\n    &:hover, &:focus-visible { color: blue; }\n  }\n  @media (min-width: 768px) {\n    & { padding: 2rem; }\n  }\n}"],
  ["53_data_url_svg", ".icon { background-image: url(data:image/svg+xml;utf8,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16'><path d='M0 0h16v16H0z'/></svg>); }"],
  ["54_url_quoted_and_escaped", ".a { background: url(\"a/b(1).png\"), url(c\\)d.png), URL(e.svg); }"],
  ["55_calc_clamp_min_max", ".box { width: clamp(16rem, calc(50% - (2rem + 4px)), min(64rem, 100vw)); }"],
  ["56_grid_areas", ".layout {\n  display: grid;\n  grid-template-areas:\n    \"header header\"\n    \"nav    main\"\n    \"footer footer\";\n  grid-template-columns: 240px 1fr;\n}"],
  ["57_tailwind_escapes", ".md\\:w-1\\/2\\! { width: 50% !important; }\n.\\31 00\\% { width: 100%; }\n.bg-\\[\\#1da1f2\\] { background-color: #1da1f2; }"],
  ["58_attribute_selectors", "input[type=\"text\" i]:not([disabled]), a[href^=\"https://\"][target=\"_blank\"] { color: navy; }"],
  ["59_progid_filter", ".ie { filter: progid:DXImageTransform.Microsoft.gradient(startColorstr='#ffffff', endColorstr='#000000'); }"],
  ["60_bom_utf8", "\uFEFF.bom { color: red; }\n"],
  ["61_unicode_emoji", ".badge::after { content: \"café ★ 🚀 日本語\"; }\n/* résumé • 日本語 */"],
  ["62_strings_escapes_multiline", ".s { content: \"hello \\\"world\\\" \\\\ line1\\\nline2\"; font-family: 'O\\'Reilly', sans-serif; }"],
  ["63_vendor_prefix_cases", ".u {\n  user-select: none;\n  backdrop-filter: blur(8px) !IMPORTANT;\n  appearance: none;\n}\n.existing {\n  -webkit-user-select: text;\n  user-select: text;\n}\n.dup {\n  user-select: all;\n  user-select: none;\n}"],
  ["64_minified_bootstrap_like", ".btn{display:inline-block;font-weight:400;line-height:1.5;color:#212529;text-align:center;user-select:none;background-color:transparent;border:1px solid transparent;padding:.375rem .75rem;font-size:1rem;border-radius:.25rem;transition:color .15s ease-in-out,background-color .15s ease-in-out}.btn-primary{color:#fff;background-color:#0d6efd;border-color:#0d6efd}"],
  ["65_complex_gradients_shadows", ".hero {\n  background:\n    radial-gradient(circle at 20% 20%, rgba(59, 130, 246, 0.35), transparent 50%),\n    linear-gradient(135deg, #0f172a 0%, #1e293b 50%, #334155 100%);\n  box-shadow: 0 1px 2px rgba(0,0,0,.05), inset 0 1px 0 hsla(0, 0%, 100%, 0.1);\n}"],
  ["66_decl_no_value_and_colon", ".a { color: ; --x: ; background: /* only comment */ ; }"],
  ["67_pseudo_and_combinators", "ul > li + li ~ li:nth-child(2n+1 of .active):is(:hover, :focus-within)::marker { color: crimson; }"],
];

const ERROR_FIXTURES = [
  ["err_unclosed_block", "a { color: red"],
  ["err_unclosed_nested", "a {\n  b { color: red;\n}"],
  ["err_unexpected_close", "a { color: red; }}"],
  ["err_unclosed_string_dq", "a { content: \"hello; }"],
  ["err_unclosed_string_sq", "a { content: 'hello; }"],
  ["err_unclosed_comment", "a {\n  /* oops"],
  ["err_unclosed_bracket_sq", "a[href=1 { color: red; }"],
  ["err_unclosed_url", "a { background: url(foo.png; }"],
  ["err_unnamed_atrule", "@ { color: red; }"],
  ["err_unknown_word", "a { bogus; }"],
  ["err_missed_semicolon", "a {\n  color: red\n  margin: 0;\n}"],
  ["err_double_colon", "a { color:: red; }"],
  ["err_precedence", "a } /* unclosed"],
];

const cmdArgs = process.argv.slice(2);
if (cmdArgs.length === 0) {
  console.error("Usage: node test/diff_postcss.mjs <cmd> [args...]");
  process.exit(2);
}

const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "purs-postcss-diff-"));
try {
  // Also include the full ~120 KB bench_app.css if present!
  const benchCssPath = path.resolve(path.dirname(new URL(import.meta.url).pathname), "../fixtures/bench_app.css");
  const allFixtures = [...VALID_FIXTURES];
  if (fs.existsSync(benchCssPath)) {
    allFixtures.push(["68_bench_app_120kb", fs.readFileSync(benchCssPath, "utf8")]);
  }

  const rtLines = [];
  const trLines = [];
  const entries = [];
  for (const [name, css] of allFixtures) {
    const inPath = path.join(tmpDir, `${name}.css`);
    const rtOut = path.join(tmpDir, `${name}.rt.out`);
    const trOut = path.join(tmpDir, `${name}.tr.out`);
    fs.writeFileSync(inPath, css, "utf8");
    rtLines.push(`${inPath}\t${rtOut}`);
    trLines.push(`${inPath}\t${trOut}`);
    entries.push({ name, css, inPath, rtOut, trOut });
  }

  const rtManifest = path.join(tmpDir, "rt.manifest");
  const trManifest = path.join(tmpDir, "tr.manifest");
  fs.writeFileSync(rtManifest, rtLines.join("\n") + "\n", "utf8");
  fs.writeFileSync(trManifest, trLines.join("\n") + "\n", "utf8");

  execFileSync(cmdArgs[0], [...cmdArgs.slice(1), "batch-roundtrip", rtManifest], { encoding: "utf8", maxBuffer: 64 * 1024 * 1024 });
  execFileSync(cmdArgs[0], [...cmdArgs.slice(1), "batch-transform", trManifest], { encoding: "utf8", maxBuffer: 64 * 1024 * 1024 });

  let rtPass = 0, rtFail = 0;
  let trPass = 0, trFail = 0;

  for (const e of entries) {
    const expectedRt = postcss.parse(e.css).toString();
    const actualRt = fs.existsSync(e.rtOut) ? fs.readFileSync(e.rtOut, "utf8") : "<MISSING>";
    if (expectedRt === actualRt) {
      rtPass++;
    } else {
      rtFail++;
      console.error(`ROUNDTRIP MISMATCH [${e.name}]:`);
      console.error(`  expected (${expectedRt.length}): ${JSON.stringify(expectedRt.slice(0, 200))}`);
      console.error(`  actual   (${actualRt.length}): ${JSON.stringify(actualRt.slice(0, 200))}`);
    }

    const expectedTr = applyNodeBenchTransform(postcss.parse(e.css));
    const actualTr = fs.existsSync(e.trOut) ? fs.readFileSync(e.trOut, "utf8") : "<MISSING>";
    if (expectedTr === actualTr) {
      trPass++;
    } else {
      trFail++;
      console.error(`TRANSFORM MISMATCH [${e.name}]:`);
      console.error(`  expected (${expectedTr.length}): ${JSON.stringify(expectedTr.slice(0, 200))}`);
      console.error(`  actual   (${actualTr.length}): ${JSON.stringify(actualTr.slice(0, 200))}`);
    }
  }

  let errPass = 0, errFail = 0;
  for (const [name, css] of ERROR_FIXTURES) {
    let expectedErr = null;
    try {
      postcss.parse(css);
    } catch (e) {
      expectedErr = `CssSyntaxError: ${e.line}:${e.column}: ${e.reason}`;
    }
    const inPath = path.join(tmpDir, `${name}.css`);
    fs.writeFileSync(inPath, css, "utf8");
    const out = execFileSync(cmdArgs[0], [...cmdArgs.slice(1), "check-error", inPath], { encoding: "utf8" }).trim();
    const actualErr = out.startsWith("ERR\t") ? out.slice(4) : out;
    if (expectedErr === actualErr) {
      errPass++;
    } else {
      errFail++;
      console.error(`ERROR MISMATCH [${name}]:`);
      console.error(`  expected: ${expectedErr}`);
      console.error(`  actual:   ${actualErr}`);
    }
  }

  console.log(
    `DIFF_ORACLE roundtrip=${rtPass}/${entries.length} transform=${trPass}/${entries.length} errors=${errPass}/${ERROR_FIXTURES.length}`
  );
  if (rtFail > 0 || trFail > 0 || errFail > 0) {
    process.exit(1);
  }
} finally {
  fs.rmSync(tmpDir, { recursive: true, force: true });
}
