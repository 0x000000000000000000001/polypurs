import fs from "node:fs";
import path from "node:path";

// Deterministically generates a realistic ~130 KB ES2022 JavaScript module bundle
// exercising all real-world JS constructs: classes, private fields, static blocks,
// async/await, generators, arrow functions, destructuring, optional chaining,
// nullish coalescing, nested template literals, regexes, switch/try/catch/finally,
// for-in/for-of/for-await, BigInt/hex/bin/oct/float literals, imports/exports, comments.

const HEADER = `// Auto-generated deterministic ES2022 benchmark bundle for acorn parity & perf
import EventEmitter, { once as waitOnce } from "node:events";
import * as crypto from "node:crypto";
import { performance } from "node:perf_hooks";

const MAX_RETRIES = 5;
const MASK_FLAGS = 0xFF_0F_A5;
const BIN_MASK = 0b1010_0101_1100_0011;
const OCT_PERMS = 0o7_5_5;
const BIG_OFFSET = 1_000_000_000n;
const BIG_HEX = 0xff_ee_ddn;
const ROUTE_RE = /^\\/api\\/v(\\d+)\\/([a-z0-9_-]+)(?:\\/([^/?#]+))?$/i;
const TOKEN_RE = /[a-z_$][a-z0-9_$]*|\\d+(?:_\\d+)*(?:\\.\\d+)?|\\/[^/]+\\/[gimsuy]*/g;

`;

function makeModuleSection(idx) {
  const cname = `ServicePipeline_${idx}`;
  const fname = `runPipeline_${idx}`;
  const hname = `computeMetrics_${idx}`;
  const tag = `svc_${idx}`;
  const seed = (idx * 7919 + 104729) % 10000;
  return `
/* Section ${idx}: pipeline service, state machine, query planner, and codec */
export class ${cname} extends EventEmitter {
  static version = ${idx + 1};
  static defaultLimit = ${100 + (idx % 50)};
  static #registryCount = 0;
  static {
    this.#registryCount += 1;
    this.defaultLimit = Math.max(16, this.defaultLimit);
  }

  #cache = new Map();
  #pending = 0;
  #secret = 0x${(seed + 4096).toString(16)};

  constructor(endpoint, { timeout = ${500 + (idx % 10) * 100}, retries = MAX_RETRIES, headers = {}, ...extra } = {}) {
    super();
    this.endpoint = endpoint ?? \`https://svc-${idx}.internal/v\${${cname}.version}\`;
    this.timeout = timeout;
    this.retries = retries;
    this.headers = { "x-service": "${tag}", ...headers };
    this.extra = extra;
  }

  get activeCount() {
    return this.#pending;
  }

  set activeCount(v) {
    this.#pending = v >= 0 ? v : 0;
  }

  static hasPrivate(obj) {
    return #cache in obj && #pending in obj;
  }

  [Symbol.toStringTag]() {
    return \`${cname}(active=\${this.#pending}, seed=\${this.#secret})\`;
  }

  async *streamRecords(source, filter = (row) => row?.score >= 0.5) {
    let seq = 0;
    for await (const batch of source) {
      if (!batch || batch.length === 0) continue;
      for (const { id, path: routePath = "/", tags = [], meta: { weight = 1.0, active = true } = {} } of batch) {
        if (!active) continue;
        const m = ROUTE_RE.exec(routePath);
        const version = m ? Number(m[1]) : 1;
        const resource = m?.[2] ?? "default";
        const item = {
          id,
          seq: ++seq,
          version,
          resource,
          score: ((weight * 2.5 + version) ** 2) / (1 + tags.length),
          label: \`\${resource}:\${seq > 10 ? \`hi-\${id}\` : \`lo-\${id}\`}\`,
        };
        if (filter(item)) {
          this.#cache.set(id, item);
          yield item;
        }
      }
    }
  }

  async dispatch(req, ...middlewares) {
    let attempt = 0;
    let lastErr = null;
    retryLoop: while (attempt <= this.retries) {
      this.#pending++;
      try {
        let ctx = {
          req,
          ts: performance.now(),
          flags: (MASK_FLAGS & BIN_MASK) | (OCT_PERMS << 2) ^ (attempt >>> 1),
          cursor: BIG_OFFSET + BIG_HEX,
        };
        for (let i = 0; i < middlewares.length; i++) {
          const mw = middlewares[i];
          const nextCtx = await mw?.(ctx, { attempt, tag: "${tag}" });
          if (nextCtx === null) break retryLoop;
          ctx = nextCtx ?? ctx;
        }
        switch (ctx.req?.method ?? "GET") {
          case "GET":
          case "HEAD":
            return { ok: true, status: 200, cached: this.#cache.has(ctx.req?.id), ctx };
          case "POST":
          case "PUT": {
            const payload = ctx.req?.body ?? {};
            const [first = "none", , third = "fallback", ...rest] = payload.items ?? [];
            return { ok: true, status: 201, first, third, extraLen: rest.length };
          }
          case "DELETE":
            this.#cache.delete(ctx.req?.id);
            return { ok: true, status: 204 };
          default:
            return { ok: false, status: 405, err: \`Unsupported \${ctx.req?.method}\` };
        }
      } catch (err) {
        lastErr = err;
        attempt += 1;
        if (attempt > this.retries) throw lastErr;
        continue retryLoop;
      } finally {
        this.#pending = this.#pending > 0 ? this.#pending - 1 : 0;
      }
    }
    return { ok: false, status: 503, err: lastErr?.message ?? "unavailable" };
  }
}

export function ${hname}(records, threshold = ${(seed % 17) + 1}.5) {
  let sum = 0, minVal = 1e9, maxVal = -1e9, count = 0;
  const hist = { low: 0, mid: 0, high: 0 };
  for (let i = 0; i < records.length; i++) {
    const rec = records[i];
    const v = (rec?.value ?? 0) * 1.25 - (rec?.penalty ?? 0) / 2;
    if (v < minVal) minVal = v;
    if (v > maxVal) maxVal = v;
    sum += v;
    count++;
    if (v < threshold) hist.low++;
    else if (v < threshold * 2) hist.mid++;
    else hist.high++;
  }
  const avg = count > 0 ? sum / count : 0;
  const tokens = \`avg=\${avg.toFixed?.(2) ?? avg} cnt=\${count}\`.match(TOKEN_RE) ?? [];
  return { sum, minVal, maxVal, avg, count, hist, tokens };
}

export const ${fname} = async (items, opts = {}) => {
  const pipe = new ${cname}(opts?.endpoint, opts);
  const normalize = x => ({ ...x, score: (x.score ?? 1) ** 1.5 });
  const mapped = items.map((el, idx) => normalize({ ...el, idx }));
  let acc = 0;
  for (const key in pipe.headers) {
    acc += key.length;
  }
  let k = 0;
  do {
    acc += k * 3;
    k++;
  } while (k < 4);
  const metrics = ${hname}(mapped, opts?.threshold);
  const res = await pipe.dispatch({ method: "POST", id: "${tag}", body: { items: mapped } }, async c => c);
  return { res, metrics, acc, url: import.meta.url };
};
`;
}

const FOOTER = `
export default async function mainEntry(input) {
  const { items = [], opts = {} } = input ?? {};
  const out = await runPipeline_0(items, opts);
  return { ok: Boolean(out?.res?.ok), out };
}
`;

const parts = [HEADER];
for (let i = 0; i < 32; i++) {
  parts.push(makeModuleSection(i));
}
parts.push(FOOTER);
const bundle = parts.join("\n");
const outPath = path.join(path.dirname(new URL(import.meta.url).pathname), "bench_bundle.js");
fs.writeFileSync(outPath, bundle, "utf8");
console.log(`Generated ${outPath}: ${bundle.length} chars (${(bundle.length / 1024).toFixed(1)} KB)`);
