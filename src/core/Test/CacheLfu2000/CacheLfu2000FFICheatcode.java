package ffi.Test.CacheLfu2000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class CacheLfu2000FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private CacheLfu2000FFICheatcodeFfi() {}

    private static final class OpArrays {
        final boolean[] isPut;
        final int[] k;
        final int[] v;

        OpArrays(boolean[] isPut, int[] k, int[] v) {
            this.isPut = isPut;
            this.k = k;
            this.v = v;
        }
    }

    private static int hashI32(int k) {
        int x = k;
        x = ((x >>> 16) ^ x) * 0x45d9f3b;
        return (x >>> 16) ^ x;
    }

    private static boolean lfuLess(int[] ifreq, int[] itick, int a, int b) {
        int fa = ifreq[a];
        int fb = ifreq[b];
        return fa < fb || (fa == fb && itick[a] < itick[b]);
    }

    private static void htSet(int[] htKey, int[] htPos, int key, int newp) {
        int s = hashI32(key) & 511;
        while (htPos[s] != -1) {
            if (htPos[s] >= 0 && htKey[s] == key) {
                htPos[s] = newp;
                break;
            }
            s = (s + 1) & 511;
        }
    }

    private static void swapItems(int[] ik, int[] iv, int[] ifreq, int[] itick, int a, int b) {
        int tk = ik[a];
        ik[a] = ik[b];
        ik[b] = tk;
        int tv = iv[a];
        iv[a] = iv[b];
        iv[b] = tv;
        int tf = ifreq[a];
        ifreq[a] = ifreq[b];
        ifreq[b] = tf;
        int tt = itick[a];
        itick[a] = itick[b];
        itick[b] = tt;
    }

    private static void siftDown(
        int[] ik,
        int[] iv,
        int[] ifreq,
        int[] itick,
        int sz,
        int[] htKey,
        int[] htPos,
        int i
    ) {
        while (true) {
            int l = i * 2 + 1;
            if (l >= sz) {
                break;
            }
            int s = (l + 1 < sz && lfuLess(ifreq, itick, l + 1, l)) ? l + 1 : l;
            if (lfuLess(ifreq, itick, s, i)) {
                swapItems(ik, iv, ifreq, itick, i, s);
                htSet(htKey, htPos, ik[i], i);
                htSet(htKey, htPos, ik[s], s);
                i = s;
            } else {
                break;
            }
        }
    }

    private static void siftUp(
        int[] ik,
        int[] iv,
        int[] ifreq,
        int[] itick,
        int[] htKey,
        int[] htPos,
        int i
    ) {
        while (i > 0) {
            int p = (i - 1) >> 1;
            if (lfuLess(ifreq, itick, i, p)) {
                swapItems(ik, iv, ifreq, itick, i, p);
                htSet(htKey, htPos, ik[i], i);
                htSet(htKey, htPos, ik[p], p);
                i = p;
            } else {
                break;
            }
        }
    }

    private static OpArrays buildOps(int n) {
        boolean[] isPut = new boolean[n];
        int[] k = new int[n];
        int[] v = new int[n];
        for (int i = 0; i < n; i++) {
            isPut[i] = (i % 3 == 0);
            k[i] = (i * 29 + 7) % 180;
            v[i] = (i * 13 + 3) % 997;
        }
        return new OpArrays(isPut, k, v);
    }

    private static int run(OpArrays ops, int count) {
        int m = Math.min(Math.max(0, count), ops.k.length);
        int[] ik = new int[128];
        int[] iv = new int[128];
        int[] ifreq = new int[128];
        int[] itick = new int[128];
        int[] htKey = new int[512];
        int[] htPos = new int[512];
        Arrays.fill(htPos, -1);

        int sz = 0;
        int clk = 0;
        long acc = 0L;

        boolean[] opIsPut = ops.isPut;
        int[] opK = ops.k;
        int[] opV = ops.v;

        for (int i = 0; i < m; i++) {
            int key = opK[i];
            int s = hashI32(key) & 511;
            int found = -1;
            int firstTomb = -1;
            while (htPos[s] != -1) {
                int slotVal = htPos[s];
                if (slotVal == -2) {
                    if (firstTomb < 0) {
                        firstTomb = s;
                    }
                } else if (htKey[s] == key) {
                    found = slotVal;
                    break;
                }
                s = (s + 1) & 511;
            }
            if (!opIsPut[i]) {
                if (found < 0) {
                    acc = (acc * 5L + 1L) % MOD;
                    continue;
                }
                acc = (acc * 5L + iv[found]) % MOD;
                clk++;
                ifreq[found]++;
                itick[found] = clk;
                siftDown(ik, iv, ifreq, itick, sz, htKey, htPos, found);
            } else {
                clk++;
                if (found >= 0) {
                    iv[found] = opV[i];
                    ifreq[found]++;
                    itick[found] = clk;
                    siftDown(ik, iv, ifreq, itick, sz, htKey, htPos, found);
                } else if (sz >= 128) {
                    htSet(htKey, htPos, ik[0], -2);
                    ik[0] = key;
                    iv[0] = opV[i];
                    ifreq[0] = 1;
                    itick[0] = clk;
                    int ins = firstTomb >= 0 ? firstTomb : s;
                    htKey[ins] = key;
                    htPos[ins] = 0;
                    siftDown(ik, iv, ifreq, itick, sz, htKey, htPos, 0);
                } else {
                    int idx = sz++;
                    ik[idx] = key;
                    iv[idx] = opV[i];
                    ifreq[idx] = 1;
                    itick[idx] = clk;
                    int ins = firstTomb >= 0 ? firstTomb : s;
                    htKey[ins] = key;
                    htPos[ins] = idx;
                    siftUp(ik, iv, ifreq, itick, htKey, htPos, idx);
                }
            }
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final OpArrays ops = buildOps(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(ops, count);
        };
    }
}
