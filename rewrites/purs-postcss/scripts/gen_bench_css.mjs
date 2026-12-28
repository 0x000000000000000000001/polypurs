#!/usr/bin/env node
// Deterministic generator for fixtures/bench_app.css (~120 KB realistic stylesheet).
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const outPath = path.resolve(__dirname, "../fixtures/bench_app.css");

const parts = [];

parts.push(`@charset "UTF-8";
@layer reset, tokens, base, components, utilities;
@import url("https://fonts.example.com/css2?family=Inter:wght@400;600;700&display=swap") layer(base);

/* Global design system tokens */
:root {
  --font-sans: "Inter", -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;
  --font-mono: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  --color-bg: #0f172a;
  --color-fg: #f8fafc;
  --color-accent: #3b82f6;
  --color-accent-hover: #2563eb;
  --radius-sm: 0.25rem;
  --radius-md: 0.5rem;
  --radius-lg: 0.75rem;
  --shadow-card: 0 10px 25px -5px rgba(15, 23, 42, 0.25), 0 4px 10px -2px rgba(15, 23, 42, 0.15);
  --space-unit: 0.25rem;
  --transition-fast: 150ms cubic-bezier(0.4, 0, 0.2, 1);
}

@layer reset {
  *, *::before, *::after {
    box-sizing: border-box;
    border: 0 solid currentColor;
  }
  html, body {
    margin: 0;
    padding: 0;
    font-family: var(--font-sans);
    line-height: 1.5;
    -webkit-font-smoothing: antialiased;
  }
}
`);

const themes = ["primary", "secondary", "success", "warning", "danger", "info", "neutral", "accent"];
const sizes = ["xs", "sm", "md", "lg", "xl", "2xl"];
const breakpoints = [
  ["sm", "640px"],
  ["md", "768px"],
  ["lg", "1024px"],
  ["xl", "1280px"],
];
const colors = [
  "#0f172a", "#1e293b", "#334155", "#475569",
  "#2563eb", "#3b82f6", "#0ea5e9", "#14b8a6",
  "#10b981", "#22c55e", "#eab308", "#f97316",
  "#ef4444", "#ec4899", "#a855f7", "#6366f1",
];

// Generate realistic component blocks, nested selectors, gradients, data URLs, keyframes, @media, @supports
for (let i = 0; i < 65; i++) {
  const theme = themes[i % themes.length];
  const sz = sizes[i % sizes.length];
  const c1 = colors[i % colors.length];
  const c2 = colors[(i + 5) % colors.length];
  const bp = breakpoints[i % breakpoints.length];
  const pad = ((i % 6) + 1) * 4;
  const gap = ((i % 4) + 1) * 2;
  const imp = i % 3 === 0 ? " !IMPORTANT" : (i % 3 === 1 ? "!important" : " !important");

  parts.push(`
/* Component module #${i}: ${theme}-${sz} */
@layer components {
  .cmp-${i}-${theme},
  .cmp-${i}-${theme}[data-size="${sz}"]:not([aria-disabled="true"]) {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(clamp(12rem, calc(50% - ${pad}px), 28rem), 1fr));
    gap: calc(var(--space-unit) * ${gap});
    padding: ${pad}px ${pad + 4}px;
    color: ${c1};
    background: linear-gradient(${(i * 15) % 360}deg, ${c1} 0%, ${c2} 100%);
    border-radius: var(--radius-md);
    box-shadow: var(--shadow-card);
    user-select: none;
    backdrop-filter: blur(${4 + (i % 8)}px);
    appearance: none;
    transition: transform var(--transition-fast), opacity var(--transition-fast);
    /* Inline note for icon mask */
    background-image: url(data:image/svg+xml;utf8,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16'><path d='M2 8h12'/></svg>);
  }

  .cmp-${i}-${theme}:hover > .cmp-title,
  .cmp-${i}-${theme}:focus-visible > .cmp-title {
    color: ${c2}${imp};
    text-decoration: underline;
    outline: 2px solid ${c1};
    outline-offset: 2px;
  }

  .cmp-${i}-${theme} .cmp-badge::before {
    content: "tag-${i}: \\"ready\\"";
    font-family: var(--font-mono);
    font-size: ${11 + (i % 5)}px;
    font-weight: 600;
    --badge-offset: calc(${pad}px / 2);
    margin-inline-end: var(--badge-offset);
  }
}

@supports (display: grid) and (backdrop-filter: blur(4px)) {
  .cmp-${i}-glass {
    display: flex;
    align-items: center;
    justify-content: space-between;
    backdrop-filter: saturate(180%) blur(12px);
    -webkit-user-select: text;
    user-select: text;
  }
}

@media screen and (min-width: ${bp[1]}) {
  .${bp[0]}\\:cmp-${i}-span\\/${(i % 4) + 2} {
    grid-column: span ${(i % 4) + 1} / span ${(i % 4) + 1};
    padding-inline: ${pad * 2}px${imp};
  }
}
`);

  if (i % 5 === 0) {
    parts.push(`@keyframes cmp-pulse-${i} {
  0%, 100% {
    opacity: 1;
    transform: translate3d(0, 0, 0) scale(1);
  }
  50% {
    opacity: 0.72;
    transform: translate3d(0, -2px, 0) scale(1.02);
  }
}
`);
  }
}

// Add utility classes (Tailwind-style escaped selectors)
parts.push(`\n/* Utility classes */\n@layer utilities {\n`);
for (let u = 0; u < 160; u++) {
  const c = colors[u % colors.length];
  const val = (u % 16) * 0.25;
  parts.push(`  .u-p-${u} { padding: ${val}rem; }\n`);
  parts.push(`  .hover\\:u-bg-${u}\\/90:hover { background-color: ${c}; opacity: 0.9 !important; }\n`);
}
parts.push(`}\n`);

const css = parts.join("");
fs.writeFileSync(outPath, css, "utf8");
console.log(`Wrote ${outPath} (${Buffer.byteLength(css, "utf8")} bytes)`);
