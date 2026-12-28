import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const __dirname = path.dirname(fileURLToPath(import.meta.url));

// Deterministic PRNG (Mulberry32)
function makeRng(seed) {
  let a = seed >>> 0;
  return function next() {
    a |= 0;
    a = (a + 0x6d2b79f5) | 0;
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

function pick(rng, arr) {
  return arr[Math.floor(rng() * arr.length)];
}

function randInt(rng, lo, hi) {
  return lo + Math.floor(rng() * (hi - lo + 1));
}

// ============================================================================
// Schema 0: E-Commerce Order (OpenAPI / Draft-07)
// Exercises: $ref, oneOf, if/then/else, dependencies, pattern, patternProperties,
//            enum, required, additionalProperties: false, multipleOf, uniqueItems
// ============================================================================
const orderSchema = {
  $schema: "http://json-schema.org/draft-07/schema#",
  definitions: {
    Address: {
      type: "object",
      required: ["street", "city", "postalCode", "country"],
      properties: {
        street: { type: "string", minLength: 3, maxLength: 100 },
        city: { type: "string", minLength: 2, maxLength: 60 },
        state: { type: "string", minLength: 2, maxLength: 40 },
        postalCode: { type: "string", pattern: "^[A-Z0-9]{4,10}$" },
        country: { type: "string", enum: ["US", "FR", "DE", "GB", "JP", "CA", "AU"] },
      },
      additionalProperties: false,
    },
    OrderItem: {
      type: "object",
      required: ["sku", "title", "quantity", "unitPrice", "taxable"],
      properties: {
        sku: { type: "string", pattern: "^[A-Z]{2,4}-[0-9]{4,6}$" },
        title: { type: "string", minLength: 2, maxLength: 80 },
        quantity: { type: "integer", minimum: 1, maximum: 500 },
        unitPrice: { type: "number", minimum: 0.01, maximum: 100000, multipleOf: 0.01 },
        taxable: { type: "boolean" },
        tags: {
          type: "array",
          items: { type: "string", minLength: 1, maxLength: 24 },
          maxItems: 8,
          uniqueItems: true,
        },
      },
      additionalProperties: false,
    },
    Payment: {
      oneOf: [
        {
          type: "object",
          required: ["method", "last4", "brand"],
          properties: {
            method: { const: "card" },
            last4: { type: "string", pattern: "^[0-9]{4}$" },
            brand: { type: "string", enum: ["visa", "mastercard", "amex"] },
          },
          additionalProperties: false,
        },
        {
          type: "object",
          required: ["method", "iban"],
          properties: {
            method: { const: "bank_transfer" },
            iban: { type: "string", pattern: "^[A-Z]{2}[0-9]{14,22}$" },
          },
          additionalProperties: false,
        },
        {
          type: "object",
          required: ["method", "wallet", "network"],
          properties: {
            method: { const: "crypto" },
            wallet: { type: "string", pattern: "^0x[0-9a-f]{40}$" },
            network: { type: "string", enum: ["ethereum", "polygon", "arbitrum"] },
          },
          additionalProperties: false,
        },
      ],
    },
  },
  type: "object",
  required: ["orderId", "status", "currency", "createdAt", "customerEmail", "shippingAddress", "items", "payment", "expressShipping"],
  properties: {
    orderId: { type: "string", pattern: "^ORD-[0-9]{4}-[0-9]{6}$" },
    status: { type: "string", enum: ["pending", "paid", "packed", "shipped", "delivered", "cancelled"] },
    currency: { type: "string", enum: ["USD", "EUR", "GBP", "JPY", "CAD", "AUD"] },
    createdAt: { type: "string", pattern: "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$" },
    customerEmail: { type: "string", minLength: 5, maxLength: 100, pattern: "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}$" },
    shippingAddress: { $ref: "#/definitions/Address" },
    billingAddress: { $ref: "#/definitions/Address" },
    items: {
      type: "array",
      minItems: 1,
      maxItems: 25,
      items: { $ref: "#/definitions/OrderItem" },
    },
    payment: { $ref: "#/definitions/Payment" },
    expressShipping: { type: "boolean" },
    carrier: { type: "string", enum: ["dhl", "fedex", "ups", "chronopost"] },
    deliveryWindow: { type: "string", enum: ["morning", "afternoon", "evening"] },
    couponCode: { type: "string", pattern: "^[A-Z0-9]{5,12}$" },
    discountAmount: { type: "number", minimum: 0, maximum: 5000, multipleOf: 0.01 },
    metadata: {
      type: "object",
      patternProperties: {
        "^x_[a-z0-9_]+$": { type: "string", maxLength: 64 },
      },
      additionalProperties: false,
    },
  },
  dependencies: {
    couponCode: ["discountAmount"],
  },
  if: {
    properties: { expressShipping: { const: true } },
    required: ["expressShipping"],
  },
  then: {
    required: ["carrier", "deliveryWindow"],
  },
  additionalProperties: false,
};

// ============================================================================
// Schema 1: User Profile & RBAC Account
// Exercises: allOf, not, uniqueItems, pattern, enum, minLength/maxLength, bounds
// ============================================================================
const userSchema = {
  $schema: "http://json-schema.org/draft-07/schema#",
  type: "object",
  required: ["id", "username", "email", "role", "tier", "active", "age", "permissions", "preferences"],
  properties: {
    id: { type: "integer", minimum: 1, maximum: 100000000 },
    username: { type: "string", minLength: 3, maxLength: 24, pattern: "^[a-z0-9_-]+$" },
    email: { type: "string", pattern: "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}$" },
    displayName: { type: "string", minLength: 1, maxLength: 48 },
    role: { type: "string", enum: ["guest", "member", "editor", "admin", "auditor"] },
    tier: { type: "string", enum: ["free", "pro", "enterprise"] },
    active: { type: "boolean" },
    age: { type: "integer", minimum: 13, maximum: 130 },
    score: { type: "number", minimum: 0, exclusiveMaximum: 1000 },
    permissions: {
      type: "array",
      minItems: 1,
      maxItems: 10,
      uniqueItems: true,
      items: {
        type: "string",
        enum: ["read", "write", "delete", "invite", "billing", "audit", "deploy", "export"],
      },
    },
    preferences: {
      type: "object",
      required: ["theme", "locale", "digest"],
      properties: {
        theme: { type: "string", enum: ["light", "dark", "system"] },
        locale: { type: "string", pattern: "^[a-z]{2}-[A-Z]{2}$" },
        digest: { type: "boolean" },
      },
      additionalProperties: false,
    },
  },
  allOf: [
    {
      not: {
        properties: {
          role: { const: "guest" },
          tier: { const: "enterprise" },
        },
        required: ["role", "tier"],
      },
    },
  ],
  additionalProperties: false,
};

// ============================================================================
// Schema 2: Product Catalog Entry
// Exercises: tuple items + additionalItems, contains, propertyNames, type arrays
// ============================================================================
const catalogSchema = {
  $schema: "http://json-schema.org/draft-07/schema#",
  type: "object",
  required: ["sku", "name", "category", "pricing", "dimensions", "attributes", "stock"],
  properties: {
    sku: { type: "string", pattern: "^[A-Z]{2,4}-[0-9]{4,8}$" },
    name: { type: "string", minLength: 2, maxLength: 120 },
    category: { type: "string", enum: ["electronics", "books", "apparel", "home", "sports", "tools"] },
    stock: { type: "integer", minimum: 0, maximum: 1000000 },
    pricing: {
      type: "object",
      required: ["currency", "basePrice", "tiers"],
      properties: {
        currency: { type: "string", enum: ["USD", "EUR", "GBP"] },
        basePrice: { type: "number", exclusiveMinimum: 0, multipleOf: 0.01 },
        tiers: {
          type: "array",
          minItems: 1,
          maxItems: 6,
          items: {
            type: "object",
            required: ["minQty", "price"],
            properties: {
              minQty: { type: "integer", minimum: 1 },
              price: { type: "number", exclusiveMinimum: 0, multipleOf: 0.01 },
            },
            additionalProperties: false,
          },
          contains: {
            type: "object",
            properties: { minQty: { const: 1 } },
            required: ["minQty"],
          },
        },
      },
      additionalProperties: false,
    },
    dimensions: {
      type: "array",
      items: [
        { type: "number", exclusiveMinimum: 0, maximum: 5000 },
        { type: "number", exclusiveMinimum: 0, maximum: 5000 },
        { type: "number", exclusiveMinimum: 0, maximum: 5000 },
      ],
      minItems: 3,
      additionalItems: false,
    },
    attributes: {
      type: "object",
      minProperties: 1,
      maxProperties: 12,
      propertyNames: { type: "string", pattern: "^[a-z][a-z0-9_]{1,24}$" },
      additionalProperties: { type: ["string", "number", "boolean"] },
    },
  },
  additionalProperties: false,
};

// ============================================================================
// Schema 3: Recursive Expression AST
// Exercises: recursive $ref, oneOf, anyOf, enum, const, nested recursion
// ============================================================================
const astSchema = {
  $schema: "http://json-schema.org/draft-07/schema#",
  definitions: {
    Expr: {
      oneOf: [
        {
          type: "object",
          required: ["kind", "value"],
          properties: {
            kind: { const: "lit" },
            value: { anyOf: [{ type: "number" }, { type: "boolean" }, { type: "string", maxLength: 64 }, { type: "null" }] },
          },
          additionalProperties: false,
        },
        {
          type: "object",
          required: ["kind", "name"],
          properties: {
            kind: { const: "var" },
            name: { type: "string", pattern: "^[a-zA-Z_][a-zA-Z0-9_]{0,31}$" },
          },
          additionalProperties: false,
        },
        {
          type: "object",
          required: ["kind", "op", "arg"],
          properties: {
            kind: { const: "unary" },
            op: { type: "string", enum: ["-", "!", "~"] },
            arg: { $ref: "#/definitions/Expr" },
          },
          additionalProperties: false,
        },
        {
          type: "object",
          required: ["kind", "op", "left", "right"],
          properties: {
            kind: { const: "binary" },
            op: { type: "string", enum: ["+", "-", "*", "/", "==", "!=", "<", "<=", ">", ">=", "&&", "||"] },
            left: { $ref: "#/definitions/Expr" },
            right: { $ref: "#/definitions/Expr" },
          },
          additionalProperties: false,
        },
        {
          type: "object",
          required: ["kind", "callee", "args"],
          properties: {
            kind: { const: "call" },
            callee: { type: "string", pattern: "^[a-zA-Z_][a-zA-Z0-9_]{0,31}$" },
            args: { type: "array", maxItems: 8, items: { $ref: "#/definitions/Expr" } },
          },
          additionalProperties: false,
        },
      ],
    },
  },
  $ref: "#/definitions/Expr",
};

// ============================================================================
// Realistic Document Generators (70% valid, 30% targeted invalid mutations)
// ============================================================================

const countries = ["US", "FR", "DE", "GB", "JP", "CA", "AU"];
const cities = ["Paris", "Lyon", "Berlin", "Austin", "London", "Tokyo", "Toronto", "Sydney"];
const statuses = ["pending", "paid", "packed", "shipped", "delivered", "cancelled"];
const currencies = ["USD", "EUR", "GBP", "JPY", "CAD", "AUD"];
const carriers = ["dhl", "fedex", "ups", "chronopost"];
const windows = ["morning", "afternoon", "evening"];
const tagPool = ["fragile", "gift", "eco", "sale", "new", "bulk", "vip", "priority", "digital", "insured"];

function genOrder(rng, makeInvalid) {
  const express = rng() < 0.4;
  const hasCoupon = rng() < 0.35;
  const numItems = randInt(rng, 1, 5);
  const items = [];
  for (let i = 0; i < numItems; i++) {
    const tagCount = randInt(rng, 0, 4);
    const chosenTags = [];
    for (let t = 0; t < tagCount; t++) {
      const candidate = tagPool[(i * 3 + t * 2) % tagPool.length];
      if (!chosenTags.includes(candidate)) chosenTags.push(candidate);
    }
    items.push({
      sku: `${pick(rng, ["EL", "BK", "APP", "HOM", "SPT"])}-${randInt(rng, 1000, 99999)}`,
      title: `Product Item ${randInt(rng, 1, 999)}`,
      quantity: randInt(rng, 1, 20),
      unitPrice: Math.round(randInt(rng, 100, 49999)) / 100,
      taxable: rng() < 0.8,
      tags: chosenTags,
    });
  }
  const pKind = randInt(rng, 0, 2);
  let payment;
  if (pKind === 0) {
    payment = { method: "card", last4: String(randInt(rng, 1000, 9999)), brand: pick(rng, ["visa", "mastercard", "amex"]) };
  } else if (pKind === 1) {
    payment = { method: "bank_transfer", iban: `FR${randInt(rng, 10000000, 99999999)}${randInt(rng, 10000000, 99999999)}` };
  } else {
    payment = { method: "crypto", wallet: "0x" + "a1b2c3d4e5".repeat(4), network: pick(rng, ["ethereum", "polygon", "arbitrum"]) };
  }
  const doc = {
    orderId: `ORD-2026-${String(randInt(rng, 100000, 999999))}`,
    status: pick(rng, statuses),
    currency: pick(rng, currencies),
    createdAt: `2026-${String(randInt(rng, 1, 12)).padStart(2, "0")}-${String(randInt(rng, 1, 28)).padStart(2, "0")}T12:30:00Z`,
    customerEmail: `user${randInt(rng, 1, 9999)}@shop-example.org`,
    shippingAddress: {
      street: `${randInt(rng, 1, 999)} Main Avenue`,
      city: pick(rng, cities),
      postalCode: `AB${randInt(rng, 1000, 9999)}`,
      country: pick(rng, countries),
    },
    items,
    payment,
    expressShipping: express,
    metadata: { x_source: "web", x_region: "eu_west" },
  };
  if (express) {
    doc.carrier = pick(rng, carriers);
    doc.deliveryWindow = pick(rng, windows);
  }
  if (hasCoupon) {
    doc.couponCode = `SAVE${randInt(rng, 10, 99)}`;
    doc.discountAmount = Math.round(randInt(rng, 500, 5000)) / 100;
  }

  if (makeInvalid) {
    const mode = randInt(rng, 0, 8);
    if (mode === 0) doc.orderId = "BAD-ID";
    else if (mode === 1) doc.customerEmail = "not-an-email";
    else if (mode === 2) doc.items[0].unitPrice = 12.345; // fails multipleOf 0.01
    else if (mode === 3) doc.items[0].tags = ["dup", "dup"]; // fails uniqueItems
    else if (mode === 4) { doc.expressShipping = true; delete doc.carrier; } // fails if/then
    else if (mode === 5) { doc.couponCode = "PROMO99"; delete doc.discountAmount; } // fails dependencies
    else if (mode === 6) doc.metadata.badKey = "nope"; // fails patternProperties + additionalProperties: false
    else if (mode === 7) doc.payment = { method: "card", last4: "123" }; // fails oneOf
    else doc.unexpectedExtra = 123; // fails additionalProperties: false
  }
  return doc;
}

const roles = ["guest", "member", "editor", "admin", "auditor"];
const tiers = ["free", "pro", "enterprise"];
const perms = ["read", "write", "delete", "invite", "billing", "audit", "deploy", "export"];
const locales = ["en-US", "fr-FR", "de-DE", "ja-JP", "en-GB"];

function genUser(rng, makeInvalid) {
  let role = pick(rng, roles);
  let tier = pick(rng, tiers);
  if (role === "guest" && tier === "enterprise") tier = "free";
  const permCount = randInt(rng, 1, 5);
  const chosenPerms = [];
  for (let i = 0; i < permCount; i++) {
    const p = perms[(i * 2 + randInt(rng, 0, 7)) % perms.length];
    if (!chosenPerms.includes(p)) chosenPerms.push(p);
  }
  if (chosenPerms.length === 0) chosenPerms.push("read");
  const doc = {
    id: randInt(rng, 1, 500000),
    username: `dev_user_${randInt(rng, 1, 99999)}`,
    email: `dev${randInt(rng, 1, 9999)}@company.io`,
    displayName: rng() < 0.2 ? "Alice \uD83D\uDE80" : `User ${randInt(rng, 1, 999)}`,
    role,
    tier,
    active: rng() < 0.85,
    age: randInt(rng, 18, 75),
    score: Math.round(rng() * 9990) / 10,
    permissions: chosenPerms,
    preferences: {
      theme: pick(rng, ["light", "dark", "system"]),
      locale: pick(rng, locales),
      digest: rng() < 0.5,
    },
  };
  if (makeInvalid) {
    const mode = randInt(rng, 0, 6);
    if (mode === 0) { doc.role = "guest"; doc.tier = "enterprise"; } // fails allOf/not
    else if (mode === 1) doc.username = "INVALID UPPER!";
    else if (mode === 2) doc.age = 12;
    else if (mode === 3) doc.score = 1000; // fails exclusiveMaximum
    else if (mode === 4) doc.permissions = ["read", "write", "read"]; // fails uniqueItems
    else if (mode === 5) doc.preferences.locale = "english";
    else doc.preferences.extra = true;
  }
  return doc;
}

const categories = ["electronics", "books", "apparel", "home", "sports", "tools"];

function genCatalog(rng, makeInvalid) {
  const base = Math.round(randInt(rng, 500, 99999)) / 100;
  const doc = {
    sku: `${pick(rng, ["ELC", "BOK", "APP", "HOM", "SPT", "TLS"])}-${randInt(rng, 10000, 999999)}`,
    name: rng() < 0.15 ? "Caf\u00E9 Mug \u2615 Deluxe" : `Catalog Widget #${randInt(rng, 1, 9999)}`,
    category: pick(rng, categories),
    stock: randInt(rng, 0, 5000),
    pricing: {
      currency: pick(rng, ["USD", "EUR", "GBP"]),
      basePrice: base,
      tiers: [
        { minQty: 1, price: base },
        { minQty: 10, price: Math.max(0.01, Math.round(base * 90) / 100) },
      ],
    },
    dimensions: [
      Math.round(randInt(rng, 10, 500)) / 10,
      Math.round(randInt(rng, 10, 500)) / 10,
      Math.round(randInt(rng, 10, 500)) / 10,
    ],
    attributes: {
      color: pick(rng, ["red", "blue", "black", "white"]),
      weight_g: randInt(rng, 50, 5000),
      recyclable: rng() < 0.7,
    },
  };
  if (makeInvalid) {
    const mode = randInt(rng, 0, 5);
    if (mode === 0) doc.dimensions.push(10); // fails additionalItems: false
    else if (mode === 1) doc.pricing.tiers = [{ minQty: 5, price: base }]; // fails contains minQty: 1
    else if (mode === 2) doc.attributes["BAD-KEY"] = "x"; // fails propertyNames
    else if (mode === 3) doc.attributes.nested = { nope: true }; // fails additionalProperties union type
    else if (mode === 4) doc.stock = -1;
    else doc.sku = "bad_sku";
  }
  return doc;
}

const binOps = ["+", "-", "*", "/", "==", "!=", "<", "<=", ">", ">=", "&&", "||"];
const unOps = ["-", "!", "~"];
const varNames = ["x", "y", "z", "count", "total", "price", "is_valid", "delta"];
const fnNames = ["max", "min", "clamp", "abs", "round", "coalesce"];

function genExpr(rng, depth, injectBug) {
  if (depth <= 0) {
    if (injectBug) return { kind: "var", name: "9invalid_ident" };
    if (rng() < 0.5) {
      const k = randInt(rng, 0, 3);
      const val = k === 0 ? randInt(rng, -100, 100) : k === 1 ? rng() < 0.5 : k === 2 ? "tok" : null;
      return { kind: "lit", value: val };
    }
    return { kind: "var", name: pick(rng, varNames) };
  }
  const choice = randInt(rng, 0, 2);
  if (choice === 0) {
    return {
      kind: "unary",
      op: injectBug && depth === 1 ? "???" : pick(rng, unOps),
      arg: genExpr(rng, depth - 1, injectBug && depth > 1),
    };
  }
  if (choice === 1) {
    return {
      kind: "binary",
      op: pick(rng, binOps),
      left: genExpr(rng, depth - 1, injectBug),
      right: genExpr(rng, depth - 1, false),
    };
  }
  const nArgs = randInt(rng, 1, 3);
  const args = [];
  for (let i = 0; i < nArgs; i++) {
    args.push(genExpr(rng, depth - 1, injectBug && i === nArgs - 1));
  }
  return {
    kind: "call",
    callee: pick(rng, fnNames),
    args,
  };
}

function main() {
  const rng = makeRng(20261226);
  const schemas = [orderSchema, userSchema, catalogSchema, astSchema];
  const docs = [];
  const totalDocs = 2000;
  for (let i = 0; i < totalDocs; i++) {
    const schemaIdx = i % 4;
    const makeInvalid = (i % 10) >= 7; // 70% valid, 30% invalid
    let d;
    if (schemaIdx === 0) d = genOrder(rng, makeInvalid);
    else if (schemaIdx === 1) d = genUser(rng, makeInvalid);
    else if (schemaIdx === 2) d = genCatalog(rng, makeInvalid);
    else d = genExpr(rng, 3, makeInvalid);
    docs.push({ s: schemaIdx, d });
  }
  const outPath = path.join(__dirname, "bench_workload.json");
  fs.writeFileSync(outPath, JSON.stringify({ schemas, docs }));
  const sizeKb = (fs.statSync(outPath).size / 1024).toFixed(1);
  console.log(`Generated ${outPath}: ${schemas.length} schemas, ${docs.length} docs (${sizeKb} KB)`);
}

main();
