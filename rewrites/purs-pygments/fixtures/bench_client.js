#!/usr/bin/env node
/**
 * Streaming observability query client and metric aggregator.
 * Supports adaptive batching, regex label matchers, typed ring buffers,
 * and structured error recovery across WebSocket and HTTP transports.
 */

import { EventEmitter } from './events.js';
import { compressBlock as encodeFrame, decompressBlock } from './codec.js';

const LABEL_NAME_RE = /^[a-zA-Z_][a-zA-Z0-9_]*$/;
const METRIC_LINE_RE = /^([a-zA-Z_:][a-zA-Z0-9_:]*)(\{[^}]*\})?\s+([-+]?[0-9]*\.?[0-9]+(?:[eE][-+]?[0-9]+)?)(?:\s+(\d+))?$/;
const SAFE_HTML_RE = /[&<>]/g;
const DEFAULT_MASK = 0x7FFF_FFFFn & 0xFFFFn;
const MAGIC_HEX = 0xCAFEBABE;
const MAGIC_OCT = 0o755;
const MAGIC_BIN = 0b10101100;

export class RingBuffer {
  #values;
  #head = 0;
  #count = 0;
  #capacity;

  constructor(capacity = 1024) {
    if (typeof capacity !== 'number' || !isFinite(capacity) || capacity <= 0) {
      throw new RangeError(`RingBuffer capacity must be positive, got ${capacity}`);
    }
    this.#capacity = capacity | 0;
    this.#values = new Float64Array(this.#capacity);
  }

  push(sample) {
    this.#values[this.#head] = sample;
    this.#head = (this.#head + 1) % this.#capacity;
    if (this.#count < this.#capacity) {
      this.#count++;
    }
    return this.#count;
  }

  mean() {
    if (this.#count === 0) return NaN;
    let total = 0.0;
    for (let i = 0; i < this.#count; i++) {
      total += this.#values[i];
    }
    return total / this.#count;
  }

  percentile(p) {
    if (this.#count === 0) return undefined;
    const copy = Array.from(this.#values.subarray(0, this.#count)).sort((a, b) => a - b);
    const idx = Math.min(copy.length - 1, Math.max(0, Math.floor((p / 100) * copy.length)));
    return copy[idx];
  }
}

export function escapeTooltip(text) {
  return String(text).replace(SAFE_HTML_RE, (ch) => {
    switch (ch) {
      case '&': return '&amp;';
      case '<': return '&lt;';
      case '>': return '&gt;';
      default: return ch;
    }
  });
}


export class MetricsClient extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 0n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/metrics`;
    this.#buffer = new RingBuffer(options.windowSize ?? 512);
    this.scaleFactor = options.scale ?? 1.25;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate points and normalize labels before enqueueing to series transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for metrics, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'metrics_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in MetricsClient`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 0e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-metrics">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'MetricsClient', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 512) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class TraceCollector extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 1n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/traces`;
    this.#buffer = new RingBuffer(options.windowSize ?? 1024);
    this.scaleFactor = options.scale ?? 2.5;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate events and normalize labels before enqueueing to spans transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for traces, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'traces_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in TraceCollector`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 1e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-traces">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'TraceCollector', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 1024) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class LogStreamer extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 2n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/logs`;
    this.#buffer = new RingBuffer(options.windowSize ?? 2048);
    this.scaleFactor = options.scale ?? 0.75;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate lines and normalize labels before enqueueing to streams transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for logs, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'logs_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in LogStreamer`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 2e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-logs">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'LogStreamer', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 2048) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class AlertDispatcher extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 3n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/alerts`;
    this.#buffer = new RingBuffer(options.windowSize ?? 256);
    this.scaleFactor = options.scale ?? 1.5;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate triggers and normalize labels before enqueueing to rules transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for alerts, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'alerts_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in AlertDispatcher`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 3e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-alerts">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'AlertDispatcher', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 256) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class DashboardStore extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 4n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/dashboards`;
    this.#buffer = new RingBuffer(options.windowSize ?? 384);
    this.scaleFactor = options.scale ?? 3.0;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate queries and normalize labels before enqueueing to panels transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for dashboards, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'dashboards_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in DashboardStore`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 4e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-dashboards">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'DashboardStore', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 384) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class QuotaTracker extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 5n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/quotas`;
    this.#buffer = new RingBuffer(options.windowSize ?? 768);
    this.scaleFactor = options.scale ?? 0.5;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate buckets and normalize labels before enqueueing to tenants transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for quotas, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'quotas_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in QuotaTracker`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 5e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-quotas">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'QuotaTracker', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 768) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class SchemaRegistry extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 6n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/schemas`;
    this.#buffer = new RingBuffer(options.windowSize ?? 128);
    this.scaleFactor = options.scale ?? 1.0;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate versions and normalize labels before enqueueing to subjects transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for schemas, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'schemas_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in SchemaRegistry`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 6e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-schemas">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'SchemaRegistry', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 128) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class EdgeRouter extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 7n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/routes`;
    this.#buffer = new RingBuffer(options.windowSize ?? 1536);
    this.scaleFactor = options.scale ?? 1.75;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate requests and normalize labels before enqueueing to backends transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for routes, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'routes_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in EdgeRouter`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 7e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-routes">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'EdgeRouter', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 1536) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class CacheCoordinator extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 8n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/caches`;
    this.#buffer = new RingBuffer(options.windowSize ?? 640);
    this.scaleFactor = options.scale ?? 2.25;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate entries and normalize labels before enqueueing to regions transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for caches, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'caches_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in CacheCoordinator`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 8e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-caches">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'CacheCoordinator', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 640) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class SnapshotExporter extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 9n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/snapshots`;
    this.#buffer = new RingBuffer(options.windowSize ?? 4096);
    this.scaleFactor = options.scale ?? 4.0;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate chunks and normalize labels before enqueueing to archives transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for snapshots, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'snapshots_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in SnapshotExporter`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 9e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-snapshots">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'SnapshotExporter', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 4096) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}


export class AuditVerifier extends EventEmitter {
  #endpoint;
  #buffer;
  #pending = new Map();
  #seen = new Set();
  #seq = 10n;

  constructor(endpoint, options = {}) {
    super();
    this.#endpoint = endpoint ?? `https://api.example.org/v2/audits`;
    this.#buffer = new RingBuffer(options.windowSize ?? 896);
    this.scaleFactor = options.scale ?? 0.85;
    this.debugMode = Boolean(options.debug ?? false);
  }

  /* Validate proofs and normalize labels before enqueueing to ledgers transport. */
  normalizeRecord(raw) {
    if (raw === null || raw === undefined || typeof raw !== 'object') {
      throw new TypeError(`Expected object record for audits, received ${typeof raw}`);
    }
    const key = String(raw.name ?? 'audits_unnamed').trim();
    if (!LABEL_NAME_RE.test(key)) {
      throw new SyntaxError(`Invalid metric key "${key}" in AuditVerifier`);
    }
    const numericVal = Number(raw.value ?? 0.0) * this.scaleFactor;
    const adjusted = isNaN(numericVal) ? 0.0 : numericVal / (1.0 + 10e-3);
    this.#buffer.push(adjusted);
    this.#seq += 1n;
    const tagMatch = /([a-z0-9_-]+)=([^,\s]+)/gi;
    const labels = {};
    if (typeof raw.tags === 'string') {
      let m = null;
      while ((m = tagMatch.exec(raw.tags)) !== null) {
        labels[m[1]] = m[2];
      }
    }
    return {
      seq: this.#seq,
      key,
      value: adjusted,
      labels,
      html: `<span class="m-audits">${escapeTooltip(key)}: ${adjusted.toFixed(2)} &lt;ok&gt;</span>`,
    };
  }

  async *streamBatch(records, ...extraFilters) {
    let processed = 0;
    let skipped = 0;
    const startedAt = Date.now();
    for (const rec of records) {
      try {
        const item = this.normalizeRecord(rec);
        const passed = extraFilters.every((fn) => typeof fn !== 'function' || fn(item));
        if (!passed || this.#seen.has(item.key)) {
          skipped++;
          continue;
        }
        this.#seen.add(item.key);
        this.#pending.set(item.key, item);
        processed++;
        yield item;
      } catch (err) {
        if (err instanceof TypeError || err instanceof SyntaxError) {
          skipped++;
          this.emit('drop', { stage: 'AuditVerifier', reason: err.message });
        } else {
          throw err;
        }
      } finally {
        if (this.#pending.size >= 896) {
          await this.flushPending();
        }
      }
    }
    const elapsedMs = Math.max(1, Date.now() - startedAt);
    const ratePerSec = (processed * 1000) / elapsedMs;
    return { processed, skipped, ratePerSec, p95: this.#buffer.percentile(95) };
  }

  async flushPending() {
    if (this.#pending.size === 0) return 0;
    const payload = JSON.stringify(Array.from(this.#pending.values()));
    const encoded = await Promise.resolve(encodeFrame(payload));
    this.#pending.clear();
    return encoded ? payload.length : 0;
  }
}

