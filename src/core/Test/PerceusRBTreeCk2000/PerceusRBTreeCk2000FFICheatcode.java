package ffi.Test.PerceusRBTreeCk2000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusRBTreeCk2000FFICheatcodeFfi {
    private static final int MOD = 1_000_003;
    private static final byte RED = 0;
    private static final byte BLACK = 1;

    private PerceusRBTreeCk2000FFICheatcodeFfi() {}

    private static final class Arena {
        byte[] color;
        int[] left;
        int[] key;
        int[] val;
        int[] right;
        int len;

        Arena(int initCap) {
            int cap = Math.max(1024, initCap);
            this.color = new byte[cap];
            this.left = new int[cap];
            this.key = new int[cap];
            this.val = new int[cap];
            this.right = new int[cap];
            this.color[0] = BLACK;
            this.len = 1;
        }

        private void grow() {
            int nextCap = color.length * 2;
            color = Arrays.copyOf(color, nextCap);
            left = Arrays.copyOf(left, nextCap);
            key = Arrays.copyOf(key, nextCap);
            val = Arrays.copyOf(val, nextCap);
            right = Arrays.copyOf(right, nextCap);
        }

        private int alloc(byte c, int l, int k, int v, int r) {
            int id = len++;
            if (id >= color.length) {
                grow();
            }
            color[id] = c;
            left[id] = l;
            key[id] = k;
            val[id] = v;
            right[id] = r;
            return id;
        }

        private int balance1(int kv, int vv, int t, int x) {
            if (x == 0) {
                return 0;
            }
            int xl = left[x];
            int xr = right[x];
            int xk = key[x];
            int xv = val[x];
            if (xl != 0 && color[xl] == RED) {
                int lNew = alloc(BLACK, left[xl], key[xl], val[xl], right[xl]);
                int rNew = alloc(BLACK, xr, kv, vv, t);
                return alloc(RED, lNew, xk, xv, rNew);
            }
            if (xr != 0 && color[xr] == RED) {
                int lNew = alloc(BLACK, xl, xk, xv, left[xr]);
                int rNew = alloc(BLACK, right[xr], kv, vv, t);
                return alloc(RED, lNew, key[xr], val[xr], rNew);
            }
            int lNew = alloc(RED, xl, xk, xv, xr);
            return alloc(BLACK, lNew, kv, vv, t);
        }

        private int balance2(int t, int kv, int vv, int x) {
            if (x == 0) {
                return 0;
            }
            int xl = left[x];
            int xr = right[x];
            int xk = key[x];
            int xv = val[x];
            if (xl != 0 && color[xl] == RED) {
                int lNew = alloc(BLACK, t, kv, vv, left[xl]);
                int rNew = alloc(BLACK, right[xl], xk, xv, xr);
                return alloc(RED, lNew, key[xl], val[xl], rNew);
            }
            if (xr != 0 && color[xr] == RED) {
                int lNew = alloc(BLACK, t, kv, vv, xl);
                int rNew = alloc(BLACK, left[xr], key[xr], val[xr], right[xr]);
                return alloc(RED, lNew, xk, xv, rNew);
            }
            int rNew = alloc(RED, xl, xk, xv, xr);
            return alloc(BLACK, t, kv, vv, rNew);
        }

        private int ins(int t, int kx, int vx) {
            if (t == 0) {
                return alloc(RED, 0, kx, vx, 0);
            }
            byte tc = color[t];
            int tl = left[t];
            int tk = key[t];
            int tv = val[t];
            int tr = right[t];
            if (tc == RED) {
                if (kx < tk) {
                    return alloc(RED, ins(tl, kx, vx), tk, tv, tr);
                }
                if (tk < kx) {
                    return alloc(RED, tl, tk, tv, ins(tr, kx, vx));
                }
                return alloc(RED, tl, kx, vx, tr);
            }
            if (kx < tk) {
                int nl = ins(tl, kx, vx);
                if (tl != 0 && color[tl] == RED) {
                    return balance1(tk, tv, tr, nl);
                }
                return alloc(BLACK, nl, tk, tv, tr);
            }
            if (tk < kx) {
                int nr = ins(tr, kx, vx);
                if (tr != 0 && color[tr] == RED) {
                    return balance2(tl, tk, tv, nr);
                }
                return alloc(BLACK, tl, tk, tv, nr);
            }
            return alloc(BLACK, tl, kx, vx, tr);
        }

        int insert(int t, int k, int v) {
            boolean wasRed = t != 0 && color[t] == RED;
            int res = ins(t, k, v);
            if (wasRed && res != 0) {
                return alloc(BLACK, left[res], key[res], val[res], right[res]);
            }
            return res;
        }

        int find(int cur, int k) {
            int[] keys = this.key;
            int[] vals = this.val;
            int[] lefts = this.left;
            int[] rights = this.right;
            while (cur != 0) {
                int ck = keys[cur];
                if (k < ck) {
                    cur = lefts[cur];
                } else if (ck < k) {
                    cur = rights[cur];
                } else {
                    return vals[cur];
                }
            }
            return 0;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = (Integer) countObj;
            if (count <= 0) {
                return 0;
            }
            Arena arena = new Arena(count * 28);
            int[] snaps = new int[count / 5 + 2];
            int nSnaps = 0;
            int t = 0;
            for (int i = 0; i < count; i++) {
                int k = (i * 37 + 13) % count;
                int v = (i * 7 + 1) % 997;
                t = arena.insert(t, k, v);
                if (i % 5 == 0) {
                    snaps[nSnaps++] = t;
                }
            }
            snaps[nSnaps++] = t;
            long total = 0;
            for (int s = nSnaps - 1; s >= 0; s--) {
                int snap = snaps[s];
                long acc = 0;
                for (int i = 12; i >= 1; i--) {
                    acc = (acc + arena.find(snap, (i * 167) % 2000)) % MOD;
                }
                total = (total * 3 + acc) % MOD;
            }
            return (int) total;
        };
    }
}
