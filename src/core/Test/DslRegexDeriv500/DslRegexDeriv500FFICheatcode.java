package ffi.Test.DslRegexDeriv500;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DslRegexDeriv500FFICheatcodeFfi {
    private static final int MOD = 1_000_003;
    private static final byte RX_EMPTY = 0;
    private static final byte RX_EPS = 1;
    private static final byte RX_LIT = 2;
    private static final byte RX_ALT = 3;
    private static final byte RX_SEQ = 4;
    private static final byte RX_STAR = 5;

    private static final int ID_EMPTY = 0;
    private static final int ID_EPS = 1;

    private DslRegexDeriv500FFICheatcodeFfi() {}

    private static final class Pool {
        byte[] tag;
        byte[] ch;
        int[] a;
        int[] b;
        int len;

        Pool(int initCap) {
            int cap = Math.max(32, initCap);
            this.tag = new byte[cap];
            this.ch = new byte[cap];
            this.a = new int[cap];
            this.b = new int[cap];
            this.tag[ID_EMPTY] = RX_EMPTY;
            this.tag[ID_EPS] = RX_EPS;
            this.len = 2;
        }

        private void grow() {
            int nextCap = tag.length * 2;
            tag = Arrays.copyOf(tag, nextCap);
            ch = Arrays.copyOf(ch, nextCap);
            a = Arrays.copyOf(a, nextCap);
            b = Arrays.copyOf(b, nextCap);
        }

        int mk(byte t, byte c, int left, int right) {
            int id = len++;
            if (id >= tag.length) {
                grow();
            }
            tag[id] = t;
            ch[id] = c;
            a[id] = left;
            b[id] = right;
            return id;
        }

        boolean eq(int x, int y) {
            if (x == y) {
                return true;
            }
            byte tx = tag[x];
            if (tx != tag[y]) {
                return false;
            }
            if (tx == RX_EMPTY || tx == RX_EPS) {
                return true;
            }
            if (tx == RX_LIT) {
                return ch[x] == ch[y];
            }
            if (tx == RX_STAR) {
                return eq(a[x], a[y]);
            }
            return eq(a[x], a[y]) && eq(b[x], b[y]);
        }

        boolean nullable(int r) {
            byte tr = tag[r];
            if (tr == RX_EMPTY || tr == RX_LIT) {
                return false;
            }
            if (tr == RX_EPS || tr == RX_STAR) {
                return true;
            }
            if (tr == RX_ALT) {
                return nullable(a[r]) || nullable(b[r]);
            }
            return nullable(a[r]) && nullable(b[r]);
        }

        int alt(int x, int y) {
            if (x == ID_EMPTY) {
                return y;
            }
            if (y == ID_EMPTY) {
                return x;
            }
            if (eq(x, y)) {
                return x;
            }
            return mk(RX_ALT, (byte) 0, x, y);
        }

        int seq(int x, int y) {
            if (x == ID_EMPTY || y == ID_EMPTY) {
                return ID_EMPTY;
            }
            if (x == ID_EPS) {
                return y;
            }
            if (y == ID_EPS) {
                return x;
            }
            return mk(RX_SEQ, (byte) 0, x, y);
        }

        int deriv(byte c, int r) {
            byte tr = tag[r];
            if (tr == RX_EMPTY || tr == RX_EPS) {
                return ID_EMPTY;
            }
            if (tr == RX_LIT) {
                return ch[r] == c ? ID_EPS : ID_EMPTY;
            }
            int ra = a[r];
            int rb = b[r];
            if (tr == RX_ALT) {
                int da = deriv(c, ra);
                int db = deriv(c, rb);
                return alt(da, db);
            }
            if (tr == RX_SEQ) {
                int da = deriv(c, ra);
                int s = seq(da, rb);
                if (nullable(ra)) {
                    int db = deriv(c, rb);
                    return alt(s, db);
                }
                return s;
            }
            int da = deriv(c, ra);
            return seq(da, r);
        }
    }

    private static byte[][] buildSamples(int size) {
        String[] bodies = new String[] {
            "aababbaaba",
            "bbbaabaaab",
            "abababbbaa",
            "aaaaaaaaab",
            "bababababb"
        };
        int n = Math.max(0, size);
        byte[][] out = new byte[n][];
        for (int i = 0; i < n; i++) {
            String body = bodies[i % 5];
            String s = (i & 1) == 0 ? body + "ab" : "ba" + body;
            out[i] = s.getBytes(StandardCharsets.US_ASCII);
        }
        return out;
    }

    public static Function<Object, Object> makeAction(int size) {
        final byte[][] samples = buildSamples(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), samples.length);
            Pool pool = new Pool(256);
            int la = pool.mk(RX_LIT, (byte) 'a', 0, 0);
            int lb = pool.mk(RX_LIT, (byte) 'b', 0, 0);
            int altAb = pool.mk(RX_ALT, (byte) 0, la, lb);
            int ab = pool.mk(RX_STAR, (byte) 0, altAb, 0);
            int lb2 = pool.mk(RX_LIT, (byte) 'b', 0, 0);
            int s3 = pool.mk(RX_SEQ, (byte) 0, lb2, ab);
            int lb1 = pool.mk(RX_LIT, (byte) 'b', 0, 0);
            int s2 = pool.mk(RX_SEQ, (byte) 0, lb1, s3);
            int la1 = pool.mk(RX_LIT, (byte) 'a', 0, 0);
            int s1 = pool.mk(RX_SEQ, (byte) 0, la1, s2);
            int root = pool.mk(RX_SEQ, (byte) 0, ab, s1);
            int baseLen = pool.len;
            long acc = 0;
            for (int i = 0; i < k; i++) {
                pool.len = baseLen;
                int cur = root;
                byte[] sample = samples[i];
                for (int j = 0; j < sample.length; j++) {
                    if (cur == ID_EMPTY) {
                        break;
                    }
                    cur = pool.deriv(sample[j], cur);
                }
                boolean ok = cur != ID_EMPTY && pool.nullable(cur);
                acc = (acc * 3 + (ok ? 1 : 0)) % MOD;
            }
            return (int) acc;
        };
    }
}
