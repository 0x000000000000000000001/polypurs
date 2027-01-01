package ffi.Test.PerceusCFold12;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusCFold12FFICheatcodeFfi {
    private static final int MOD = 1_000_003;
    private static final byte TAG_VAR = 0;
    private static final byte TAG_VAL = 1;
    private static final byte TAG_ADD = 2;
    private static final byte TAG_MUL = 3;

    private PerceusCFold12FFICheatcodeFfi() {}

    private static final class Pool {
        byte[] tag;
        int[] val;
        int[] l;
        int[] r;
        int len;
        int[] chain;

        Pool(int initCap, int chainCap) {
            this.tag = new byte[initCap];
            this.val = new int[initCap];
            this.l = new int[initCap];
            this.r = new int[initCap];
            this.len = 0;
            this.chain = new int[chainCap];
        }

        private void grow() {
            int nextCap = tag.length * 2;
            tag = Arrays.copyOf(tag, nextCap);
            val = Arrays.copyOf(val, nextCap);
            l = Arrays.copyOf(l, nextCap);
            r = Arrays.copyOf(r, nextCap);
        }

        int mk(byte t, int v, int left, int right) {
            int id = len++;
            if (id >= tag.length) {
                grow();
            }
            tag[id] = t;
            val[id] = v;
            l[id] = left;
            r[id] = right;
            return id;
        }

        int build(int n, int v) {
            if (n <= 0) {
                return v == 0 ? mk(TAG_VAR, 1, 0, 0) : mk(TAG_VAL, v, 0, 0);
            }
            int left = build(n - 1, v + 1);
            int right = build(n - 1, v > 1 ? v - 1 : 0);
            return mk(TAG_ADD, 0, left, right);
        }

        private int appendOp(byte op, int e1, int e2) {
            int sp = 0;
            int cur = e1;
            while (tag[cur] == op) {
                if (sp >= chain.length) {
                    chain = Arrays.copyOf(chain, chain.length * 2);
                }
                chain[sp++] = l[cur];
                cur = r[cur];
            }
            int res = mk(op, 0, cur, e2);
            for (int i = sp - 1; i >= 0; i--) {
                res = mk(op, 0, chain[i], res);
            }
            return res;
        }

        int reassoc(int id) {
            byte t = tag[id];
            if (t == TAG_ADD || t == TAG_MUL) {
                int rl = reassoc(l[id]);
                int rr = reassoc(r[id]);
                return appendOp(t, rl, rr);
            }
            return id;
        }

        int fold(int id) {
            byte t = tag[id];
            if (t == TAG_ADD) {
                int a = fold(l[id]);
                int b = fold(r[id]);
                byte ta = tag[a];
                byte tb = tag[b];
                if (ta == TAG_VAL && tb == TAG_VAL) {
                    return mk(TAG_VAL, (val[a] + val[b]) % MOD, 0, 0);
                }
                if (ta == TAG_VAL && tb == TAG_ADD) {
                    int br = r[b];
                    int bl = l[b];
                    if (tag[br] == TAG_VAL) {
                        int c = mk(TAG_VAL, (val[a] + val[br]) % MOD, 0, 0);
                        return mk(TAG_ADD, 0, c, bl);
                    }
                    if (tag[bl] == TAG_VAL) {
                        int c = mk(TAG_VAL, (val[a] + val[bl]) % MOD, 0, 0);
                        return mk(TAG_ADD, 0, c, br);
                    }
                }
                return mk(TAG_ADD, 0, a, b);
            }
            if (t == TAG_MUL) {
                int a = fold(l[id]);
                int b = fold(r[id]);
                byte ta = tag[a];
                byte tb = tag[b];
                if (ta == TAG_VAL && tb == TAG_VAL) {
                    return mk(TAG_VAL, (int) (((long) val[a] * val[b]) % MOD), 0, 0);
                }
                if (ta == TAG_VAL && tb == TAG_MUL) {
                    int br = r[b];
                    int bl = l[b];
                    if (tag[br] == TAG_VAL) {
                        int c = mk(TAG_VAL, (int) (((long) val[a] * val[br]) % MOD), 0, 0);
                        return mk(TAG_MUL, 0, c, bl);
                    }
                    if (tag[bl] == TAG_VAL) {
                        int c = mk(TAG_VAL, (int) (((long) val[a] * val[bl]) % MOD), 0, 0);
                        return mk(TAG_MUL, 0, c, br);
                    }
                }
                return mk(TAG_MUL, 0, a, b);
            }
            return id;
        }

        int evalExpr(int id) {
            byte t = tag[id];
            if (t == TAG_VAR) {
                return 0;
            }
            if (t == TAG_VAL) {
                return val[id];
            }
            int a = evalExpr(l[id]);
            int b = evalExpr(r[id]);
            if (t == TAG_ADD) {
                return (a + b) % MOD;
            }
            return (int) (((long) a * b) % MOD);
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int n = Math.max(0, (Integer) countObj);
            int leaves = 1 << Math.min(n, 20);
            int initCap = Math.max(64, leaves * 10);
            int chainCap = Math.max(64, leaves);
            Pool pool = new Pool(initCap, chainCap);
            int e = pool.build(n, 1);
            int v1 = pool.evalExpr(e);
            int v2 = pool.evalExpr(pool.fold(pool.reassoc(e)));
            return (int) (((long) v1 * 3 + v2) % MOD);
        };
    }
}
