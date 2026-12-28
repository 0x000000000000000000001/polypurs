import fs from "node:fs";
import path from "node:path";
import { spawnSync } from "node:child_process";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";

const require = createRequire(import.meta.url);
const Ajv = require(process.env.POLYPURS_JS_REFS ? `${process.env.POLYPURS_JS_REFS}/node_modules/ajv` : "ajv");
const __dirname = path.dirname(fileURLToPath(import.meta.url));

function buildCases() {
  const cases = [];
  const add = (id, schema, data) => cases.push({ id, schema, data });

  // 1. Boolean schemas (10 cases)
  add("bool-true-null", true, null);
  add("bool-true-int", true, 42);
  add("bool-true-obj", true, { a: 1 });
  add("bool-false-null", false, null);
  add("bool-false-int", false, 0);
  add("bool-false-str", false, "");
  add("bool-empty-obj-schema", {}, { anything: [1, 2, null] });
  add("bool-prop-false-present", { properties: { a: false } }, { a: 1 });
  add("bool-prop-false-absent", { properties: { a: false } }, { b: 1 });
  add("bool-prop-true", { properties: { a: true } }, { a: [1, 2] });

  // 2. type keyword (30 cases)
  const sampleVals = [
    ["null", null],
    ["bool", true],
    ["int", 42],
    ["float", 3.14],
    ["str", "hi"],
    ["arr", [1]],
    ["obj", { a: 1 }],
  ];
  for (const t of ["null", "boolean", "integer", "number", "string", "array", "object"]) {
    for (const [vn, v] of sampleVals) {
      if (
        (t === "integer" && (vn === "int" || vn === "float" || vn === "str")) ||
        (t === "number" && (vn === "int" || vn === "float" || vn === "bool")) ||
        vn === t.slice(0, vn.length) ||
        (t === "null" && vn === "bool") ||
        (t === "boolean" && vn === "int") ||
        (t === "string" && vn === "null") ||
        (t === "array" && vn === "obj") ||
        (t === "object" && vn === "arr")
      ) {
        add(`type-${t}-on-${vn}`, { type: t }, v);
      }
    }
  }
  add("type-int-1.0", { type: "integer" }, 1.0);
  add("type-int-neg0", { type: "integer" }, -0);
  add("type-int-1e5", { type: "integer" }, 1e5);
  add("type-int-1e20", { type: "integer" }, 1e20);
  add("type-int-maxsafe", { type: "integer" }, 9007199254740991);
  add("type-int-min32", { type: "integer" }, -2147483648);
  add("type-int-frac", { type: "integer" }, 1.0001);
  add("type-union-str-null-ok1", { type: ["string", "null"] }, "abc");
  add("type-union-str-null-ok2", { type: ["string", "null"] }, null);
  add("type-union-str-null-bad", { type: ["string", "null"] }, 123);
  add("type-union-int-bool-ok1", { type: ["integer", "boolean"] }, 5);
  add("type-union-int-bool-ok2", { type: ["integer", "boolean"] }, false);
  add("type-union-int-bool-bad-float", { type: ["integer", "boolean"] }, 5.5);
  add("type-union-str-null-with-minlen-null", { type: ["string", "null"], minLength: 5 }, null);
  add("type-union-str-null-with-minlen-bad", { type: ["string", "null"], minLength: 5 }, "ab");
  add("type-union-str-null-with-minlen-ok", { type: ["string", "null"], minLength: 5 }, "abcde");

  // 3. const & enum (28 cases)
  add("const-null-ok", { const: null }, null);
  add("const-null-bad", { const: null }, false);
  add("const-false-ok", { const: false }, false);
  add("const-false-bad-0", { const: false }, 0);
  add("const-true-bad-1", { const: true }, 1);
  add("const-int-float-eq", { const: 1 }, 1.0);
  add("const-zero-negzero", { const: 0 }, -0);
  add("const-str-ok", { const: "hello" }, "hello");
  add("const-str-bad", { const: "hello" }, "Hello");
  add("const-obj-reordered", { const: { a: 1, b: [true, { c: "x" }] } }, { b: [true, { c: "x" }], a: 1.0 });
  add("const-obj-mismatch", { const: { a: 1, b: 2 } }, { a: 1, b: 3 });
  add("const-arr-order-matters", { const: [1, 2] }, [2, 1]);
  add("const-with-type-conflict", { type: "string", const: 123 }, 123);
  add("enum-str-ok", { enum: ["red", "green", "blue"] }, "green");
  add("enum-str-bad", { enum: ["red", "green", "blue"] }, "yellow");
  add("enum-str-bad-type", { enum: ["red", "green", "blue"] }, 1);
  add("enum-str-many-ok", { enum: ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j"] }, "h");
  add("enum-str-many-bad", { enum: ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j"] }, "z");
  add("enum-mixed-null", { enum: [1, "1", true, null, { a: 1 }] }, null);
  add("enum-mixed-obj-reordered", { enum: [1, { a: 1, b: 2 }] }, { b: 2, a: 1 });
  add("enum-mixed-bool-not-int", { enum: [0, 1] }, true);
  add("enum-mixed-float-eq-int", { enum: [1, 2, 3] }, 2.0);
  add("enum-mixed-many-ok", { enum: [1, 2, 3, 4, 5, 6, 7, 8, { k: "v" }] }, { k: "v" });
  add("enum-mixed-many-bad", { enum: [1, 2, 3, 4, 5, 6, 7, 8, { k: "v" }] }, { k: "w" });
  add("enum-type-conflict", { type: "integer", enum: ["a", "b"] }, "a");
  add("enum-type-union", { type: ["string", "null"], enum: ["a", "b"] }, null);
  add("enum-type-union-ok", { type: ["string", "null"], enum: ["a", "b"] }, "b");
  add("enum-with-const", { enum: [1, 2, 3], const: 2 }, 3);

  // 4. Numeric keywords (28 cases)
  add("num-min-eq", { type: "number", minimum: 5 }, 5);
  add("num-min-below", { type: "number", minimum: 5 }, 4.99);
  add("num-max-eq", { type: "number", maximum: 10 }, 10);
  add("num-max-above", { type: "number", maximum: 10 }, 10.01);
  add("num-exclMin-eq", { type: "number", exclusiveMinimum: 0 }, 0);
  add("num-exclMin-above", { type: "number", exclusiveMinimum: 0 }, 0.001);
  add("num-exclMax-eq", { type: "number", exclusiveMaximum: 10 }, 10);
  add("num-exclMax-below", { type: "number", exclusiveMaximum: 10 }, 9.999);
  add("int-min-max-ok", { type: "integer", minimum: -10, maximum: 10 }, -10);
  add("int-min-max-bad", { type: "integer", minimum: -10, maximum: 10 }, 11);
  add("int-min-float-exact", { type: "integer", minimum: 0, maximum: 10 }, 5.0);
  add("int-min-float-frac", { type: "integer", minimum: 0, maximum: 10 }, 5.5);
  add("int-excl-ok", { type: "integer", exclusiveMinimum: 0, exclusiveMaximum: 5 }, 4);
  add("int-excl-bad", { type: "integer", exclusiveMinimum: 0, exclusiveMaximum: 5 }, 5);
  add("int-large-bounds", { type: "integer", minimum: -2147483648, maximum: 9007199254740991 }, 5000000000);
  add("mult-int-ok", { type: "integer", multipleOf: 5 }, 25);
  add("mult-int-neg-ok", { type: "integer", multipleOf: 5 }, -15);
  add("mult-int-zero", { type: "integer", multipleOf: 5 }, 0);
  add("mult-int-bad", { type: "integer", multipleOf: 5 }, 23);
  add("mult-int-neg-bad", { type: "integer", multipleOf: 5 }, -23);
  add("mult-0.5-ok", { type: "number", multipleOf: 0.5 }, -2.5);
  add("mult-0.5-bad", { type: "number", multipleOf: 0.5 }, 2.25);
  add("mult-0.01-ok", { type: "number", multipleOf: 0.01 }, 1.05);
  add("mult-0.01-bad", { type: "number", multipleOf: 0.01 }, 1.055);
  add("mult-0.1-on-0.3", { type: "number", multipleOf: 0.1 }, 0.3);
  add("mult-0.0001-ok", { type: "number", multipleOf: 0.0001 }, 0.0075);
  add("num-ignored-on-str", { minimum: 10, maximum: 20, multipleOf: 2 }, "not a number");
  add("num-ignored-on-null", { exclusiveMinimum: 0 }, null);

  // 5. String keywords & regex engine (44 cases)
  add("str-minlen-ok", { type: "string", minLength: 3 }, "abc");
  add("str-minlen-bad", { type: "string", minLength: 3 }, "ab");
  add("str-maxlen-ok", { type: "string", maxLength: 3 }, "abc");
  add("str-maxlen-bad", { type: "string", maxLength: 3 }, "abcd");
  add("str-minlen-0", { type: "string", minLength: 0 }, "");
  add("str-unicode-utf8-len", { type: "string", minLength: 4, maxLength: 4 }, "caf\u00E9");
  add("str-unicode-emoji-len-ok", { type: "string", minLength: 2, maxLength: 2 }, "\uD83D\uDE00a");
  add("str-unicode-emoji-len-bad", { type: "string", minLength: 3 }, "\uD83D\uDE00a");
  add("str-ignored-on-int", { minLength: 5, pattern: "^[a-z]+$" }, 123);
  add("pat-exact-ok", { pattern: "^hello$" }, "hello");
  add("pat-exact-bad", { pattern: "^hello$" }, "hello!");
  add("pat-empty-exact-ok", { pattern: "^$" }, "");
  add("pat-empty-exact-bad", { pattern: "^$" }, "a");
  add("pat-empty-pat", { pattern: "" }, "anything");
  add("pat-prefix-ok", { pattern: "^ORD-" }, "ORD-123");
  add("pat-prefix-bad", { pattern: "^ORD-" }, "XORD-123");
  add("pat-contains-ok", { pattern: "foo" }, "barfoobaz");
  add("pat-contains-bad", { pattern: "foo" }, "barbaz");
  add("pat-class-ok", { type: "string", pattern: "^[a-z0-9_-]{3,10}$" }, "dev_1-a");
  add("pat-class-bad-char", { type: "string", pattern: "^[a-z0-9_-]{3,10}$" }, "dev!1");
  add("pat-class-bad-len", { type: "string", pattern: "^[a-z0-9_-]{3,10}$" }, "ab");
  add("pat-class-bad-unicode", { type: "string", pattern: "^[a-z0-9_-]+$" }, "abc\uD83D\uDE00");
  add("pat-neg-class-ok", { pattern: "^[^0-9]+$" }, "abc-XYZ");
  add("pat-neg-class-bad", { pattern: "^[^0-9]+$" }, "abc5xyz");
  add("pat-digit-date-ok", { pattern: "^\\d{4}-\\d{2}-\\d{2}$" }, "2026-12-26");
  add("pat-digit-date-bad", { pattern: "^\\d{4}-\\d{2}-\\d{2}$" }, "2026-1-26");
  add("pat-word-ok", { pattern: "^\\w+$" }, "Hello_123");
  add("pat-word-bad", { pattern: "^\\w+$" }, "Hello-123");
  add("pat-space-ok", { pattern: "^a\\s+b$" }, "a \t\nb");
  add("pat-space-bad", { pattern: "^a\\s+b$" }, "ab");
  add("pat-nonspace-ok", { pattern: "^\\S+$" }, "abc!@#");
  add("pat-nonspace-bad", { pattern: "^\\S+$" }, "abc def");
  add("pat-dot-no-newline", { pattern: "^a.b$" }, "a\nb");
  add("pat-dot-ok", { pattern: "^a.b$" }, "axb");
  add("pat-email-ok", { pattern: "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}$" }, "alice.smith+1@sub.example.co");
  add("pat-email-bad", { pattern: "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}$" }, "alice@localhost");
  add("pat-alt-group-ok", { pattern: "^(?:cat|dog|bird)$" }, "dog");
  add("pat-alt-group-bad", { pattern: "^(?:cat|dog|bird)$" }, "fish");
  add("pat-alt-anchored-ok", { pattern: "^cat$|^dog$" }, "cat");
  add("pat-alt-anchored-bad", { pattern: "^cat$|^dog$" }, "caterpillar");
  add("pat-wordbound-ok", { pattern: "\\bcat\\b" }, "the cat sat");
  add("pat-wordbound-bad", { pattern: "\\bcat\\b" }, "concatenate");
  add("pat-quant-lazy", { pattern: "^a+?b$" }, "aaab");
  add("pat-suffix-ok", { pattern: "\\.json$" }, "config.json");
  add("pat-suffix-bad", { pattern: "\\.json$" }, "config.json.bak");
  add("pat-url-opt", { pattern: "^https?://[a-z0-9.-]+(?:/.*)?$" }, "https://example.com/a/b");

  // 6. Array keywords (30 cases)
  add("arr-minitems-ok", { type: "array", minItems: 2 }, [1, 2]);
  add("arr-minitems-bad", { type: "array", minItems: 2 }, [1]);
  add("arr-maxitems-ok", { type: "array", maxItems: 2 }, [1, 2]);
  add("arr-maxitems-bad", { type: "array", maxItems: 2 }, [1, 2, 3]);
  add("arr-items-ok", { type: "array", items: { type: "integer" } }, [1, 2, 3]);
  add("arr-items-bad", { type: "array", items: { type: "integer" } }, [1, "x", 3]);
  add("arr-items-empty", { type: "array", items: { type: "integer" } }, []);
  add("arr-tuple-ok", { type: "array", items: [{ type: "integer" }, { type: "string" }] }, [1, "a"]);
  add("arr-tuple-short-ok", { type: "array", items: [{ type: "integer" }, { type: "string" }] }, [1]);
  add("arr-tuple-extra-default-ok", { type: "array", items: [{ type: "integer" }] }, [1, "extra", true]);
  add("arr-tuple-addfalse-ok", { type: "array", items: [{ type: "integer" }], additionalItems: false }, [1]);
  add("arr-tuple-addfalse-bad", { type: "array", items: [{ type: "integer" }], additionalItems: false }, [1, 2]);
  add("arr-tuple-addschema-ok", { type: "array", items: [{ type: "integer" }], additionalItems: { type: "string" } }, [1, "a", "b"]);
  add("arr-tuple-addschema-bad", { type: "array", items: [{ type: "integer" }], additionalItems: { type: "string" } }, [1, "a", 2]);
  add("arr-tuple-single-addfalse-empty-ok", { type: "array", items: [{ type: "integer" }], additionalItems: false }, []);
  add("arr-tuple-single-addtrue-ok", { type: "array", items: [{ type: "integer" }], additionalItems: true }, [1, "anything", null]);
  add("arr-additems-ignored-no-items", { additionalItems: false }, [1, 2, 3]);
  add("arr-additems-ignored-obj-items", { items: { type: "integer" }, additionalItems: false }, [1, 2, 3]);
  add("arr-unique-small-ok", { type: "array", uniqueItems: true }, [1, 2, "1", true, false, null]);
  add("arr-unique-small-bad-num", { type: "array", uniqueItems: true }, [1, 1.0]);
  add("arr-unique-small-bad-zero", { type: "array", uniqueItems: true }, [0, -0]);
  add("arr-unique-small-bad-obj", { type: "array", uniqueItems: true }, [{ a: 1, b: 2 }, { b: 2, a: 1 }]);
  add("arr-unique-med-ok", { type: "array", uniqueItems: true }, Array.from({ length: 30 }, (_, i) => i));
  add("arr-unique-med-bad", { type: "array", uniqueItems: true }, [...Array.from({ length: 25 }, (_, i) => i), 12]);
  add("arr-unique-large-ok", { type: "array", uniqueItems: true }, Array.from({ length: 80 }, (_, i) => `k${i}`));
  add("arr-unique-large-bad", { type: "array", uniqueItems: true }, [...Array.from({ length: 80 }, (_, i) => `k${i}`), "k42"]);
  add("arr-contains-empty", { type: "array", contains: { type: "integer" } }, []);
  add("arr-contains-ok", { type: "array", contains: { type: "integer", minimum: 10 } }, ["a", 5, 12, "b"]);
  add("arr-contains-bad", { type: "array", contains: { type: "integer", minimum: 10 } }, ["a", 5, 9]);
  add("arr-ignored-on-obj", { minItems: 5, uniqueItems: true, contains: { type: "string" } }, { a: 1 });

  // 7. Object keywords (38 cases)
  add("obj-req-ok", { type: "object", required: ["a", "b"] }, { a: 1, b: 2, c: 3 });
  add("obj-req-bad", { type: "object", required: ["a", "b"] }, { a: 1, c: 3 });
  add("obj-req-addfalse-no-props", { type: "object", required: ["a"], additionalProperties: false }, { a: 1 });
  add("obj-props-addfalse-ok", { type: "object", required: ["a"], properties: { a: { type: "integer" }, b: { type: "string" } }, additionalProperties: false }, { a: 1 });
  add("obj-props-addfalse-bad-extra", { type: "object", properties: { a: { type: "integer" } }, additionalProperties: false }, { a: 1, b: 2 });
  add("obj-props-addschema-ok", { type: "object", properties: { a: { type: "integer" } }, additionalProperties: { type: "string" } }, { a: 1, b: "ok", c: "yes" });
  add("obj-props-addschema-bad", { type: "object", properties: { a: { type: "integer" } }, additionalProperties: { type: "string" } }, { a: 1, b: 2 });
  add("obj-props-only-addfalse-empty", { type: "object", additionalProperties: false }, {});
  add("obj-props-only-addfalse-nonempty", { type: "object", additionalProperties: false }, { x: 1 });
  add("obj-props-sparse-wide-ok", { type: "object", required: ["k15"], properties: { k15: { type: "integer", minimum: 10 } } }, Object.fromEntries(Array.from({ length: 20 }, (_, i) => [`k${String(i).padStart(2, "0")}`, i])));
  add("obj-props-sparse-wide-bad", { type: "object", required: ["k15"], properties: { k15: { type: "integer", minimum: 20 } } }, Object.fromEntries(Array.from({ length: 20 }, (_, i) => [`k${String(i).padStart(2, "0")}`, i])));
  add("obj-minprops-ok", { type: "object", minProperties: 2 }, { a: 1, b: 2 });
  add("obj-minprops-bad", { type: "object", minProperties: 2 }, { a: 1 });
  add("obj-maxprops-ok", { type: "object", maxProperties: 2 }, { a: 1, b: 2 });
  add("obj-maxprops-bad", { type: "object", maxProperties: 2 }, { a: 1, b: 2, c: 3 });
  add("obj-patprops-ok", { patternProperties: { "^S_": { type: "string" }, "^I_": { type: "integer" } } }, { S_foo: "hi", I_bar: 7, other: true });
  add("obj-patprops-bad", { patternProperties: { "^S_": { type: "string" } } }, { S_foo: 123 });
  add("obj-patprops-overlap-both-must-pass-ok", { properties: { foo: { type: "integer" } }, patternProperties: { "^f": { minimum: 10 } }, additionalProperties: false }, { foo: 15, fab: 20 });
  add("obj-patprops-overlap-both-must-pass-bad", { properties: { foo: { type: "integer" } }, patternProperties: { "^f": { minimum: 10 } }, additionalProperties: false }, { foo: 5 });
  add("obj-patprops-addfalse-bad", { properties: { foo: { type: "integer" } }, patternProperties: { "^f": { minimum: 10 } }, additionalProperties: false }, { foo: 15, bar: 20 });
  add("obj-patprops-multi-overlap-bad", { patternProperties: { "^a": { minimum: 5 }, "b$": { maximum: 10 } } }, { ab: 12 });
  add("obj-patprops-multi-overlap-ok", { patternProperties: { "^a": { minimum: 5 }, "b$": { maximum: 10 } } }, { ab: 7 });
  add("obj-propnames-ok", { propertyNames: { pattern: "^[a-z]+$", maxLength: 5 } }, { foo: 1, bar: 2 });
  add("obj-propnames-bad", { propertyNames: { pattern: "^[a-z]+$", maxLength: 5 } }, { foo: 1, tooLong: 2 });
  add("obj-propnames-empty", { propertyNames: { minLength: 10 } }, {});
  add("obj-propnames-unicode", { propertyNames: { maxLength: 2 } }, { "\uD83D\uDE00a": 1 });
  add("obj-dep-arr-ok-present", { dependencies: { a: ["b", "c"] } }, { a: 1, b: 2, c: 3 });
  add("obj-dep-arr-bad-missing", { dependencies: { a: ["b", "c"] } }, { a: 1, b: 2 });
  add("obj-dep-arr-ok-absent", { dependencies: { a: ["b", "c"] } }, { d: 1 });
  add("obj-dep-arr-empty", { dependencies: { a: [] } }, { a: 1 });
  add("obj-dep-schema-ok", { dependencies: { credit_card: { required: ["billing_address"], properties: { billing_address: { type: "string" } } } } }, { credit_card: "1234", billing_address: "Paris" });
  add("obj-dep-schema-bad", { dependencies: { credit_card: { required: ["billing_address"], properties: { billing_address: { type: "string" } } } } }, { credit_card: "1234", billing_address: 999 });
  add("obj-dep-schema-absent", { dependencies: { credit_card: { required: ["billing_address"] } } }, { name: "Bob" });
  add("obj-dep-bool-false-present", { dependencies: { forbidden: false } }, { forbidden: 1 });
  add("obj-dep-bool-false-absent", { dependencies: { forbidden: false } }, { ok: 1 });
  add("obj-ignored-on-arr", { required: ["a"], minProperties: 2, dependencies: { a: ["b"] } }, [1, 2]);
  add("obj-prop-true-exempts-addfalse", { properties: { a: true }, additionalProperties: false }, { a: [1, 2, 3] });
  add("obj-addprops-schema-with-req-only", { required: ["a"], additionalProperties: { type: "integer" } }, { a: "not-int" });

  // 8. Combinators (32 cases)
  add("allOf-ok", { allOf: [{ type: "integer" }, { minimum: 5 }, { multipleOf: 5 }] }, 15);
  add("allOf-bad", { allOf: [{ type: "integer" }, { minimum: 5 }, { multipleOf: 5 }] }, 12);
  add("allOf-with-false", { allOf: [{ type: "integer" }, false] }, 5);
  add("allOf-with-true", { allOf: [true, { type: "string" }] }, "ok");
  add("anyOf-ok-first", { anyOf: [{ type: "integer" }, { type: "string" }] }, 5);
  add("anyOf-ok-second", { anyOf: [{ type: "integer" }, { type: "string" }] }, "hi");
  add("anyOf-ok-both", { anyOf: [{ minimum: 5 }, { maximum: 10 }] }, 7);
  add("anyOf-bad", { anyOf: [{ type: "integer" }, { type: "string" }] }, true);
  add("oneOf-ok", { oneOf: [{ multipleOf: 3 }, { multipleOf: 5 }] }, 9);
  add("oneOf-bad-none", { oneOf: [{ multipleOf: 3 }, { multipleOf: 5 }] }, 7);
  add("oneOf-bad-two", { oneOf: [{ multipleOf: 3 }, { multipleOf: 5 }] }, 15);
  add("oneOf-single-ok", { oneOf: [{ type: "string" }] }, "a");
  add("oneOf-single-bad", { oneOf: [{ type: "string" }] }, 1);
  add("not-ok", { not: { type: "string" } }, 42);
  add("not-bad", { not: { type: "string" } }, "hello");
  add("not-true", { not: true }, 1);
  add("not-false", { not: false }, 1);
  add("not-double", { not: { not: { type: "integer" } } }, 7);
  add("not-double-bad", { not: { not: { type: "integer" } } }, "7");
  add("if-then-else-then-ok", { if: { minimum: 0 }, then: { multipleOf: 2 }, else: { minimum: -10 } }, 4);
  add("if-then-else-then-bad", { if: { minimum: 0 }, then: { multipleOf: 2 }, else: { minimum: -10 } }, 3);
  add("if-then-else-else-ok", { if: { minimum: 0 }, then: { multipleOf: 2 }, else: { minimum: -10 } }, -5);
  add("if-then-else-else-bad", { if: { minimum: 0 }, then: { multipleOf: 2 }, else: { minimum: -10 } }, -15);
  add("if-then-only-if-false", { if: { type: "integer" }, then: { minimum: 10 } }, "str");
  add("if-then-only-if-true-bad", { if: { type: "integer" }, then: { minimum: 10 } }, 5);
  add("if-else-only-if-true", { if: { type: "integer" }, else: { minLength: 5 } }, 1);
  add("if-else-only-if-false-bad", { if: { type: "integer" }, else: { minLength: 5 } }, "ab");
  add("if-no-then-else", { if: { type: "integer" } }, "anything");
  add("then-else-no-if", { then: { type: "integer" }, else: { type: "boolean" } }, "ignored");
  add("nested-combinators-ok", { allOf: [{ type: "object" }, { anyOf: [{ required: ["a"] }, { required: ["b"] }] }, { not: { required: ["a", "b"] } }] }, { a: 1 });
  add("nested-combinators-bad", { allOf: [{ type: "object" }, { anyOf: [{ required: ["a"] }, { required: ["b"] }] }, { not: { required: ["a", "b"] } }] }, { a: 1, b: 2 });
  add("if-non-number-passes-minimum", { if: { minimum: 0 }, then: { type: "string" } }, "hi");

  // 9. $ref, JSON Pointer escaping, $defs, recursion, anchors (24 cases)
  add("ref-def-ok", { definitions: { posInt: { type: "integer", minimum: 1 } }, $ref: "#/definitions/posInt" }, 7);
  add("ref-def-bad", { definitions: { posInt: { type: "integer", minimum: 1 } }, $ref: "#/definitions/posInt" }, 0);
  add("ref-defs-ok", { $defs: { tag: { type: "string", minLength: 2 } }, $ref: "#/$defs/tag" }, "ok");
  add("ref-defs-bad", { $defs: { tag: { type: "string", minLength: 2 } }, $ref: "#/$defs/tag" }, "x");
  add("ref-chain-ok", { definitions: { a: { $ref: "#/definitions/b" }, b: { $ref: "#/definitions/c" }, c: { type: "boolean" } }, $ref: "#/definitions/a" }, true);
  add("ref-chain-bad", { definitions: { a: { $ref: "#/definitions/b" }, b: { $ref: "#/definitions/c" }, c: { type: "boolean" } }, $ref: "#/definitions/a" }, 1);
  add("ref-pointer-escape-ok", { definitions: { "a/b": { type: "integer" }, "c~d": { type: "string" }, "e f": { type: "boolean" }, "~1": { const: 9 } }, properties: { w: { $ref: "#/definitions/a~1b" }, x: { $ref: "#/definitions/c~0d" }, y: { $ref: "#/definitions/e%20f" }, z: { $ref: "#/definitions/~01" } } }, { w: 1, x: "s", y: false, z: 9 });
  add("ref-pointer-escape-bad", { definitions: { "a/b": { type: "integer" } }, $ref: "#/definitions/a~1b" }, "nope");
  add("ref-array-index-ok", { allOf: [{ type: "integer", minimum: 10 }], properties: { x: { $ref: "#/allOf/0" } } }, 15);
  add("ref-array-index-obj", { properties: { a: { anyOf: [{ type: "string", minLength: 3 }, { type: "boolean" }] }, x: { $ref: "#/properties/a/anyOf/0" } } }, { x: "ab" });
  add("ref-root-recursive-ok", { type: "object", required: ["val"], properties: { val: { type: "integer" }, next: { $ref: "#" } }, additionalProperties: false }, { val: 1, next: { val: 2, next: { val: 3 } } });
  add("ref-root-recursive-bad-deep", { type: "object", required: ["val"], properties: { val: { type: "integer" }, next: { $ref: "#" } }, additionalProperties: false }, { val: 1, next: { val: 2, next: { val: "oops" } } });
  add("ref-root-recursive-bad-extra", { type: "object", required: ["val"], properties: { val: { type: "integer" }, next: { $ref: "#" } }, additionalProperties: false }, { val: 1, next: { val: 2, bad: true } });
  const treeSchema = {
    definitions: {
      tree: {
        type: "object",
        required: ["label"],
        properties: {
          label: { type: "string", minLength: 1 },
          children: { type: "array", items: { $ref: "#/definitions/tree" } },
        },
        additionalProperties: false,
      },
    },
    $ref: "#/definitions/tree",
  };
  add("ref-tree-ok", treeSchema, { label: "root", children: [{ label: "a" }, { label: "b", children: [{ label: "c" }] }] });
  add("ref-tree-bad-leaf", treeSchema, { label: "root", children: [{ label: "a" }, { label: "b", children: [{ label: "" }] }] });
  const mutualSchema = {
    definitions: {
      expr: {
        oneOf: [
          { type: "integer" },
          { type: "object", required: ["block"], properties: { block: { $ref: "#/definitions/stmt" } }, additionalProperties: false },
        ],
      },
      stmt: {
        type: "object",
        required: ["ret"],
        properties: { ret: { $ref: "#/definitions/expr" } },
        additionalProperties: false,
      },
    },
    $ref: "#/definitions/expr",
  };
  add("ref-mutual-ok", mutualSchema, { block: { ret: { block: { ret: 42 } } } });
  add("ref-mutual-bad", mutualSchema, { block: { ret: { block: { ret: "bad" } } } });
  add("ref-with-sibling-ok", { definitions: { n: { type: "integer" } }, $ref: "#/definitions/n", minimum: 10 }, 12);
  add("ref-with-sibling-bad", { definitions: { n: { type: "integer" } }, $ref: "#/definitions/n", minimum: 10 }, 5);
  add("ref-id-anchor-ok", { definitions: { node: { $id: "#myNode", type: "object", required: ["id"], properties: { id: { type: "integer" }, child: { $ref: "#myNode" } } } }, $ref: "#myNode" }, { id: 1, child: { id: 2 } });
  add("ref-id-anchor-bad", { definitions: { node: { $id: "#myNode", type: "object", required: ["id"], properties: { id: { type: "integer" }, child: { $ref: "#myNode" } } } }, $ref: "#myNode" }, { id: 1, child: { id: "x" } });
  add("ref-recursive-not-pruned", { definitions: { n: { type: "object", properties: { sub: { type: "array", items: { $ref: "#/definitions/n" } } }, required: ["x"] } }, $ref: "#/definitions/n" }, { x: 1, sub: [{ x: 2 }, {}] });
  add("ref-boolean-def-false", { definitions: { never: false }, $ref: "#/definitions/never" }, 1);
  add("ref-boolean-def-true", { definitions: { always: true }, $ref: "#/definitions/always" }, 1);

  return cases;
}

function main() {
  const args = process.argv.slice(2);
  let cmdArgs = null;
  for (let i = 0; i < args.length; i++) {
    if (args[i] === "--cmd") {
      cmdArgs = args.slice(i + 1);
      break;
    }
  }
  if (!cmdArgs || cmdArgs.length === 0) {
    console.error("Usage: node test/diff_ajv.mjs --cmd <purs-ajv-command...>");
    process.exit(1);
  }

  const cases = buildCases();
  const casesPath = "/tmp/w4-ajv/diff_cases.json";
  fs.mkdirSync(path.dirname(casesPath), { recursive: true });
  fs.writeFileSync(casesPath, JSON.stringify(cases));

  // 1. Run real Node Ajv 8.21.0
  const ajv = new Ajv({ strict: false });
  const ajvResults = cases.map((c) => {
    const validate = ajv.compile(c.schema);
    return validate(c.data) === true;
  });

  // 2. Run purs-ajv batch
  const fullCmd = [...cmdArgs, "batch", casesPath];
  const proc = spawnSync(fullCmd[0], fullCmd.slice(1), { encoding: "utf8", maxBuffer: 64 * 1024 * 1024 });
  if (proc.status !== 0) {
    console.error("purs-ajv batch failed:", proc.stdout, proc.stderr);
    process.exit(1);
  }
  const pursResults = JSON.parse(proc.stdout.trim());
  if (pursResults.length !== cases.length) {
    console.error(`Length mismatch: got ${pursResults.length}, expected ${cases.length}`);
    process.exit(1);
  }

  let mismatches = 0;
  for (let i = 0; i < cases.length; i++) {
    if (pursResults[i] !== ajvResults[i]) {
      mismatches++;
      console.error(
        `MISMATCH #${i} [${cases[i].id}]: ajv=${ajvResults[i]} purs-ajv=${pursResults[i]}\n  schema=${JSON.stringify(cases[i].schema)}\n  data=${JSON.stringify(cases[i].data)}`
      );
    }
  }

  const validCount = ajvResults.filter(Boolean).length;
  console.log(
    `DIFF_ORACLE total=${cases.length} valid=${validCount} invalid=${cases.length - validCount} mismatches=${mismatches} cmd="${cmdArgs.join(" ")}"`
  );
  if (mismatches > 0) process.exit(1);
}

main();
