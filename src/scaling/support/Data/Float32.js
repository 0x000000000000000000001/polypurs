export const fromNumber = (x) => Math.fround(x);
export const toNumber = (x) => x;
export const fromInt = (n) => Math.fround(n | 0);

export const add = (a) => (b) => Math.fround(a + b);
export const sub = (a) => (b) => Math.fround(a - b);
export const mul = (a) => (b) => Math.fround(a * b);
export const div = (a) => (b) => Math.fround(a / b);
export const negate = (x) => Math.fround(-x);

export const eq = (a) => (b) => a === b;
export const notEq = (a) => (b) => a !== b;
export const lt = (a) => (b) => a < b;
export const lte = (a) => (b) => a <= b;
export const gt = (a) => (b) => a > b;
export const gte = (a) => (b) => a >= b;

export const sqrt = (x) => Math.fround(Math.sqrt(x));
export const abs = (x) => Math.fround(Math.abs(x));
export const min = (a) => (b) => Math.fround(Math.min(a, b));
export const max = (a) => (b) => Math.fround(Math.max(a, b));
export const clamp = (x) => (lo) => (hi) => Math.fround(Math.min(Math.max(x, lo), hi));
export const floor = (x) => Math.fround(Math.floor(x));
export const ceil = (x) => Math.fround(Math.ceil(x));
export const round = (x) => Math.fround(Math.round(x));
export const sin = (x) => Math.fround(Math.sin(x));
export const cos = (x) => Math.fround(Math.cos(x));
export const floorToInt = (x) => Math.floor(x) | 0;
