import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";
import path from "node:path";

const require = createRequire(import.meta.url);
const __dirname = path.dirname(fileURLToPath(import.meta.url));
const rootDir = path.resolve(__dirname, "..");

const prettierPath =
  process.env.PRETTIER_PATH || "/opt/homebrew/lib/node_modules/prettier";
const prettier = require(prettierPath);

const { jsonCases, jsCases } = await import(
  path.join(rootDir, "output/Test.Main/index.js")
);
const { genJsonWorkload, genJsWorkload, buildDocStress, checksumSummary } =
  await import(path.join(rootDir, "output/Main/index.js"));
const { formatJsonWith } = await import(
  path.join(rootDir, "output/Prettier.Json/index.js")
);
const { formatJsWith } = await import(
  path.join(rootDir, "output/Prettier.Js/index.js")
);
const { printDocToString } = await import(
  path.join(rootDir, "output/Prettier.Doc/index.js")
);
const { EolLF, EolCRLF } = await import(
  path.join(rootDir, "output/Prettier.Doc.Types/index.js")
);
const {
  concat,
  fill: pFill,
  group: pGroup,
  hardline: pHardline,
  hardlineWithoutBreakParent: pHardlineNoBreak,
  ifBreak: pIfBreak,
  line: pLine,
  text: pText,
} = await import(path.join(rootDir, "output/Prettier.Doc.Builders/index.js"));
const { Right } = await import(
  path.join(rootDir, "output/Data.Either/index.js")
);

const widths = [20, 40, 80, 120];
const mkOpts = (pw) => ({
  printWidth: pw,
  tabWidth: 2,
  useTabs: false,
  endOfLine: EolLF.value,
});

let jsonPassed = 0;
let jsonFailed = 0;
let jsPassed = 0;
let jsFailed = 0;
let workloadPassed = 0;
let workloadFailed = 0;
const failures = [];

// 1. JSON formatting cases across printWidths 20, 40, 80, 120
for (const c of jsonCases) {
  for (const pw of widths) {
    const got = formatJsonWith(mkOpts(pw))(c.src);
    const exp = await prettier.format(c.src, {
      parser: "json",
      printWidth: pw,
      tabWidth: 2,
    });
    if (got instanceof Right && got.value0 === exp) {
      jsonPassed++;
    } else {
      jsonFailed++;
      if (failures.length < 20) {
        failures.push(
          `JSON [${c.name} pw=${pw}]\n  EXP: ${JSON.stringify(exp)}\n  GOT: ${JSON.stringify(got instanceof Right ? got.value0 : got)}`
        );
      }
    }
  }
}

// 2. JS/TS formatting cases across printWidths 20, 40, 80, 120
for (const c of jsCases) {
  for (const pw of widths) {
    const got = formatJsWith(mkOpts(pw))(c.src);
    const exp = await prettier.format(c.src, {
      parser: "typescript",
      printWidth: pw,
      tabWidth: 2,
    });
    if (got instanceof Right && got.value0 === exp) {
      jsPassed++;
    } else {
      jsFailed++;
      if (failures.length < 20) {
        failures.push(
          `JS/TS [${c.name} pw=${pw}]\n  EXP: ${JSON.stringify(exp)}\n  GOT: ${JSON.stringify(got instanceof Right ? got.value0 : got)}`
        );
      }
    }
  }
}

// 3. Full realistic workloads (34 KB JSON + 30 KB TypeScript) at pw=80 and pw=40
const jsonWorkload = genJsonWorkload(120);
const jsWorkload = genJsWorkload(30);

for (const pw of [80, 40]) {
  const jGot = formatJsonWith(mkOpts(pw))(jsonWorkload);
  const jExp = await prettier.format(jsonWorkload, {
    parser: "json",
    printWidth: pw,
    tabWidth: 2,
  });
  if (jGot instanceof Right && jGot.value0 === jExp) {
    workloadPassed++;
  } else {
    workloadFailed++;
    failures.push(`WORKLOAD JSON(120) pw=${pw} mismatch`);
  }

  const sGot = formatJsWith(mkOpts(pw))(jsWorkload);
  const sExp = await prettier.format(jsWorkload, {
    parser: "typescript",
    printWidth: pw,
    tabWidth: 2,
  });
  if (sGot instanceof Right && sGot.value0 === sExp) {
    workloadPassed++;
  } else {
    workloadFailed++;
    failures.push(`WORKLOAD JS(30) pw=${pw} mismatch`);
  }
}

// 4. Deep Doc IR stress tree parity against Prettier's own doc.printer.printDocToString
const {
  group,
  indent,
  dedent,
  align,
  fill,
  line,
  softline,
  hardline,
  hardlineWithoutBreakParent,
  ifBreak,
  lineSuffix,
  conditionalGroup,
} = prettier.doc.builders;

function buildPrettierDocStress(depth, fillLen) {
  const fillParts = [];
  for (let i = 0; i < fillLen; i++) {
    if (i < fillLen - 1) {
      fillParts.push(`item_${i},`);
      fillParts.push(line);
    } else {
      fillParts.push(`item_${i}`);
    }
  }
  let cur = group([
    "root(",
    indent([softline, fill(fillParts), ifBreak(",", "")]),
    softline,
    ")",
    lineSuffix(" // end"),
  ]);
  for (let i = 0; i < depth; i++) {
    const probe = `probe_${i}_0123456789_0123456789_0123456789_0123456789_0123456789_0123456789_0123456789`;
    if (i % 7 === 0) {
      cur = conditionalGroup([probe, indent([softline, cur])]);
    } else if (i % 5 === 0) {
      cur = group(align(2, dedent(cur)));
    } else {
      cur = group(indent(cur));
    }
  }
  return [cur, hardline];
}

// Use depth=120 for Prettier JS (Prettier's own recursive propagateBreaks can blow
// JS stack at huge depths, while purs-prettier is iterative and handles 600+ safely).
const pursStress120 = printDocToString(mkOpts(80))(buildDocStress(120)(120));
const prettierStress120 = prettier.doc.printer.printDocToString(
  buildPrettierDocStress(120, 120),
  { printWidth: 80, tabWidth: 2 }
).formatted;
if (pursStress120 === prettierStress120) {
  workloadPassed++;
} else {
  workloadFailed++;
  failures.push(
    `DOC STRESS(120, 120) mismatch: purs=${checksumSummary(pursStress120)} prettier=${checksumSummary(prettierStress120)}`
  );
}

// 5. Direct Doc IR subtle semantics + Multi-Option matrix parity vs Prettier 3.9.4
const docParityCases = [
  {
    name: "doc/fill-mustBeFlat",
    pw: 80,
    pursDoc: pFill([
      concat([pIfBreak(pText("B"))(pText("F")), pGroup(concat([pText("x"), pHardline, pText("y")]))]),
      pLine,
      pText("z"),
    ]),
    prettierDoc: fill([
      [ifBreak("B", "F"), group(["x", hardline, "y"])],
      line,
      "z",
    ]),
  },
  {
    name: "doc/hardlineNoBreak-remeasure-flat",
    pw: 10,
    pursDoc: pGroup(
      concat([pText("a"), pHardlineNoBreak, pGroup(concat([pText("123456"), pLine, pText("789012")]))])
    ),
    prettierDoc: group([
      "a",
      hardlineWithoutBreakParent,
      group(["123456", line, "789012"]),
    ]),
  },
];
for (const dc of docParityCases) {
  const got = printDocToString(mkOpts(dc.pw))(dc.pursDoc);
  const exp = prettier.doc.printer.printDocToString(dc.prettierDoc, {
    printWidth: dc.pw,
    tabWidth: 2,
  }).formatted;
  if (got === exp) {
    workloadPassed++;
  } else {
    workloadFailed++;
    failures.push(`DOC [${dc.name} pw=${dc.pw}] EXP=${JSON.stringify(exp)} GOT=${JSON.stringify(got)}`);
  }
}

const optMatrix = [
  { name: "useTabs-tw4", purs: { printWidth: 40, tabWidth: 4, useTabs: true, endOfLine: EolLF.value }, prettier: { printWidth: 40, tabWidth: 4, useTabs: true, endOfLine: "lf" } },
  { name: "crlf-tw4", purs: { printWidth: 40, tabWidth: 4, useTabs: false, endOfLine: EolCRLF.value }, prettier: { printWidth: 40, tabWidth: 4, useTabs: false, endOfLine: "crlf" } },
  { name: "pw0", purs: { printWidth: 0, tabWidth: 2, useTabs: false, endOfLine: EolLF.value }, prettier: { printWidth: 0, tabWidth: 2, useTabs: false, endOfLine: "lf" } },
  { name: "pw1", purs: { printWidth: 1, tabWidth: 2, useTabs: false, endOfLine: EolLF.value }, prettier: { printWidth: 1, tabWidth: 2, useTabs: false, endOfLine: "lf" } },
];
const optJsonSample = "{\n  \"a\": [1, 2, 3],\n  \"b\": { \"nested\": true }\n}";
const optJsSample = "function f(a: number, b: number) { return a + b; }";
for (const om of optMatrix) {
  const jGot = formatJsonWith(om.purs)(optJsonSample);
  const jExp = await prettier.format(optJsonSample, { parser: "json", ...om.prettier });
  if (jGot instanceof Right && jGot.value0 === jExp) workloadPassed++;
  else {
    workloadFailed++;
    failures.push(`OPT-JSON [${om.name}] EXP=${JSON.stringify(jExp)} GOT=${JSON.stringify(jGot instanceof Right ? jGot.value0 : jGot)}`);
  }
  const sGot = formatJsWith(om.purs)(optJsSample);
  const sExp = await prettier.format(optJsSample, { parser: "typescript", ...om.prettier });
  if (sGot instanceof Right && sGot.value0 === sExp) workloadPassed++;
  else {
    workloadFailed++;
    failures.push(`OPT-JS [${om.name}] EXP=${JSON.stringify(sExp)} GOT=${JSON.stringify(sGot instanceof Right ? sGot.value0 : sGot)}`);
  }
}

const totalPassed = jsonPassed + jsPassed + workloadPassed;
const totalFailed = jsonFailed + jsFailed + workloadFailed;
console.log(`Prettier ${prettier.version} Differential Parity Summary:`);
console.log(
  `  JSON cases (${jsonCases.length} x 4 printWidths): ${jsonPassed}/${jsonPassed + jsonFailed}`
);
console.log(
  `  JS/TS cases (${jsCases.length} x 4 printWidths): ${jsPassed}/${jsPassed + jsFailed}`
);
console.log(
  `  Workloads + Doc IR stress: ${workloadPassed}/${workloadPassed + workloadFailed}`
);
console.log(`  TOTAL PARITY: ${totalPassed}/${totalPassed + totalFailed}`);

if (totalFailed > 0) {
  for (const f of failures) {
    console.error("FAIL:", f);
  }
  process.exit(1);
}
