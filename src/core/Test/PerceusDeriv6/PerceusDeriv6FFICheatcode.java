package ffi.Test.PerceusDeriv6;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusDeriv6FFICheatcodeFfi {
    private static final int MOD = 1_000_003;
    private static final byte TAG_VAL = 0;
    private static final byte TAG_VAR = 1;
    private static final byte TAG_ADD = 2;
    private static final byte TAG_MUL = 3;
    private static final byte TAG_POW = 4;
    private static final byte TAG_LN = 5;

    private static final int ID_ZERO = 0;
    private static final int ID_ONE = 1;
    private static final int ID_NEG_ONE = 2;

    private PerceusDeriv6FFICheatcodeFfi() {}

    private static final class Pool {
        byte[] tag;
        int[] val;
        int[] a;
        int[] b;
        int len;

        Pool(int initCap) {
            int cap = Math.max(16, initCap);
            this.tag = new byte[cap];
            this.val = new int[cap];
            this.a = new int[cap];
            this.b = new int[cap];
            this.tag[ID_ZERO] = TAG_VAL;
            this.val[ID_ZERO] = 0;
            this.tag[ID_ONE] = TAG_VAL;
            this.val[ID_ONE] = 1;
            this.tag[ID_NEG_ONE] = TAG_VAL;
            this.val[ID_NEG_ONE] = -1;
            this.len = 3;
        }

        private void grow() {
            int nextCap = tag.length * 2;
            tag = Arrays.copyOf(tag, nextCap);
            val = Arrays.copyOf(val, nextCap);
            a = Arrays.copyOf(a, nextCap);
            b = Arrays.copyOf(b, nextCap);
        }

        int mk(byte t, int v, int left, int right) {
            int id = len++;
            if (id >= tag.length) {
                grow();
            }
            tag[id] = t;
            val[id] = v;
            a[id] = left;
            b[id] = right;
            return id;
        }

        private static int modP(long x) {
            long r = x % MOD;
            return (int) (r < 0 ? r + MOD : r);
        }

        private static int pown(int baseVal, int n) {
            long acc = 1;
            long base = baseVal;
            int k = n;
            while (k > 0) {
                acc = modP(acc * base);
                k--;
            }
            return (int) acc;
        }

        int add(int x, int y) {
            byte tx = tag[x];
            byte ty = tag[y];
            if (tx == TAG_VAL && ty == TAG_VAL) {
                return mk(TAG_VAL, modP((long) val[x] + val[y]), 0, 0);
            }
            if (tx == TAG_VAL && val[x] == 0) {
                return y;
            }
            if (ty == TAG_VAL && val[y] == 0) {
                return x;
            }
            if (ty == TAG_VAL) {
                return add(y, x);
            }
            if (tx == TAG_VAL && ty == TAG_ADD) {
                int ya = a[y];
                if (tag[ya] == TAG_VAL) {
                    int s = mk(TAG_VAL, modP((long) val[x] + val[ya]), 0, 0);
                    return add(s, b[y]);
                }
            }
            if (ty == TAG_ADD && tag[a[y]] == TAG_VAL) {
                int ya = a[y];
                int yb = b[y];
                return add(ya, add(x, yb));
            }
            if (tx == TAG_ADD) {
                int xa = a[x];
                int xb = b[x];
                return add(xa, add(xb, y));
            }
            return mk(TAG_ADD, 0, x, y);
        }

        int mul(int x, int y) {
            byte tx = tag[x];
            byte ty = tag[y];
            if (tx == TAG_VAL && ty == TAG_VAL) {
                return mk(TAG_VAL, modP((long) val[x] * val[y]), 0, 0);
            }
            if ((tx == TAG_VAL && val[x] == 0) || (ty == TAG_VAL && val[y] == 0)) {
                return ID_ZERO;
            }
            if (tx == TAG_VAL && val[x] == 1) {
                return y;
            }
            if (ty == TAG_VAL && val[y] == 1) {
                return x;
            }
            if (ty == TAG_VAL) {
                return mul(y, x);
            }
            if (tx == TAG_VAL && ty == TAG_MUL) {
                int ya = a[y];
                if (tag[ya] == TAG_VAL) {
                    int p = mk(TAG_VAL, modP((long) val[x] * val[ya]), 0, 0);
                    return mul(p, b[y]);
                }
            }
            if (ty == TAG_MUL && tag[a[y]] == TAG_VAL) {
                int ya = a[y];
                int yb = b[y];
                return mul(ya, mul(x, yb));
            }
            if (tx == TAG_MUL) {
                int xa = a[x];
                int xb = b[x];
                return mul(xa, mul(xb, y));
            }
            return mk(TAG_MUL, 0, x, y);
        }

        int pow(int x, int y) {
            byte tx = tag[x];
            byte ty = tag[y];
            if (tx == TAG_VAL && ty == TAG_VAL) {
                return mk(TAG_VAL, pown(val[x], val[y]), 0, 0);
            }
            if (ty == TAG_VAL && val[y] == 0) {
                return ID_ONE;
            }
            if (ty == TAG_VAL && val[y] == 1) {
                return x;
            }
            if (tx == TAG_VAL && val[x] == 0) {
                return ID_ZERO;
            }
            return mk(TAG_POW, 0, x, y);
        }

        int ln(int x) {
            if (tag[x] == TAG_VAL && val[x] == 1) {
                return ID_ZERO;
            }
            return mk(TAG_LN, 0, x, 0);
        }

        int deriv(int x, int e) {
            byte te = tag[e];
            if (te == TAG_VAL) {
                return ID_ZERO;
            }
            if (te == TAG_VAR) {
                return val[e] == x ? ID_ONE : ID_ZERO;
            }
            int ea = a[e];
            int eb = b[e];
            if (te == TAG_ADD) {
                int da = deriv(x, ea);
                int db = deriv(x, eb);
                return add(da, db);
            }
            if (te == TAG_MUL) {
                int db = deriv(x, eb);
                int t1 = mul(ea, db);
                int da = deriv(x, ea);
                int t2 = mul(eb, da);
                return add(t1, t2);
            }
            if (te == TAG_POW) {
                int p = pow(ea, eb);
                int da = deriv(x, ea);
                int bda = mul(eb, da);
                int inv = pow(ea, ID_NEG_ONE);
                int term1 = mul(bda, inv);
                int lna = ln(ea);
                int db = deriv(x, eb);
                int term2 = mul(lna, db);
                int sum = add(term1, term2);
                return mul(p, sum);
            }
            int da = deriv(x, ea);
            int inv = pow(ea, ID_NEG_ONE);
            return mul(da, inv);
        }

        int countNodes(int e) {
            byte te = tag[e];
            if (te == TAG_VAL || te == TAG_VAR) {
                return 1;
            }
            if (te == TAG_LN) {
                return 1 + countNodes(a[e]);
            }
            return 1 + countNodes(a[e]) + countNodes(b[e]);
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int n = Math.max(0, (Integer) countObj);
            int initCap = n <= 6 ? 16_384 : 65_536;
            Pool pool = new Pool(initCap);
            int v1 = pool.mk(TAG_VAR, 1, 0, 0);
            int v2 = pool.mk(TAG_VAR, 1, 0, 0);
            int e = pool.mk(TAG_POW, 0, v1, v2);
            long acc = 0;
            for (int i = 0; i < n; i++) {
                e = pool.deriv(1, e);
                acc = (acc * 31 + pool.countNodes(e)) % MOD;
            }
            return (int) acc;
        };
    }
}
