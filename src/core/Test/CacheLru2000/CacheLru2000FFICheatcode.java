package ffi.Test.CacheLru2000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class CacheLru2000FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private CacheLru2000FFICheatcodeFfi() {}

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

    private static OpArrays buildOps(int n) {
        boolean[] isPut = new boolean[n];
        int[] k = new int[n];
        int[] v = new int[n];
        for (int i = 0; i < n; i++) {
            isPut[i] = (i % 3 == 0);
            k[i] = (i * 37 + 13) % 192;
            v[i] = (i * 11 + 5) % 997;
        }
        return new OpArrays(isPut, k, v);
    }

    private static int run(OpArrays ops, int count) {
        int m = Math.min(Math.max(0, count), ops.k.length);
        int[] nk = new int[128];
        int[] nv = new int[128];
        int[] nprev = new int[128];
        int[] nnext = new int[128];
        Arrays.fill(nprev, -1);
        Arrays.fill(nnext, -1);
        int[] htKey = new int[512];
        int[] htNode = new int[512];
        Arrays.fill(htNode, -1);

        int head = -1;
        int tail = -1;
        int sz = 0;
        long acc = 0L;

        boolean[] opIsPut = ops.isPut;
        int[] opK = ops.k;
        int[] opV = ops.v;

        for (int i = 0; i < m; i++) {
            int key = opK[i];
            int s = hashI32(key) & 511;
            int found = -1;
            int firstTomb = -1;
            while (htNode[s] != -1) {
                int slotVal = htNode[s];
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
                    acc = (acc * 3L + 1L) % MOD;
                    continue;
                }
                acc = (acc * 3L + nv[found]) % MOD;
                if (found != head) {
                    int prev = nprev[found];
                    int next = nnext[found];
                    if (prev >= 0) {
                        nnext[prev] = next;
                    }
                    if (next >= 0) {
                        nprev[next] = prev;
                    }
                    if (found == tail) {
                        tail = prev;
                    }
                    nprev[found] = -1;
                    nnext[found] = head;
                    if (head >= 0) {
                        nprev[head] = found;
                    }
                    head = found;
                }
            } else if (found >= 0) {
                nv[found] = opV[i];
                if (found != head) {
                    int prev = nprev[found];
                    int next = nnext[found];
                    if (prev >= 0) {
                        nnext[prev] = next;
                    }
                    if (next >= 0) {
                        nprev[next] = prev;
                    }
                    if (found == tail) {
                        tail = prev;
                    }
                    nprev[found] = -1;
                    nnext[found] = head;
                    if (head >= 0) {
                        nprev[head] = found;
                    }
                    head = found;
                }
            } else {
                int idx;
                if (sz < 128) {
                    idx = sz++;
                } else {
                    idx = tail;
                    int es = hashI32(nk[idx]) & 511;
                    while (htNode[es] != -1) {
                        if (htNode[es] == idx) {
                            htNode[es] = -2;
                            break;
                        }
                        es = (es + 1) & 511;
                    }
                    tail = nprev[idx];
                    if (tail >= 0) {
                        nnext[tail] = -1;
                    } else {
                        head = -1;
                    }
                }
                nk[idx] = key;
                nv[idx] = opV[i];
                nprev[idx] = -1;
                nnext[idx] = head;
                if (head >= 0) {
                    nprev[head] = idx;
                } else {
                    tail = idx;
                }
                head = idx;
                int ins = firstTomb >= 0 ? firstTomb : s;
                htKey[ins] = key;
                htNode[ins] = idx;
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
