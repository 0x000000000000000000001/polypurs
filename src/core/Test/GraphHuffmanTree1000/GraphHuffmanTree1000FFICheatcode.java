package ffi.Test.GraphHuffmanTree1000;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphHuffmanTree1000FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private GraphHuffmanTree1000FFICheatcodeFfi() {}

    private static int[] buildSyms(int n) {
        int[] out = new int[n];
        for (int i = 0; i < n; i++) {
            out[i] = (i * 37 + 11) % 256;
        }
        return out;
    }

    private static long hufWsum(int[] nw, int[] nsym, int[] nl, int[] nr, int idx, long depth) {
        int left = nl[idx];
        if (left < 0) {
            return ((long) nw[idx] * depth + nsym[idx]) % MOD;
        }
        return (hufWsum(nw, nsym, nl, nr, left, depth + 1L)
            + hufWsum(nw, nsym, nl, nr, nr[idx], depth + 1L)) % MOD;
    }

    private static void hufUp(int[] nw, int[] heap, int idx) {
        while (idx > 0) {
            int p = (idx - 1) >> 1;
            if (nw[heap[idx]] < nw[heap[p]]) {
                int tmp = heap[idx];
                heap[idx] = heap[p];
                heap[p] = tmp;
                idx = p;
            } else {
                break;
            }
        }
    }

    private static void hufDown(int[] nw, int[] heap, int sz, int idx) {
        while (true) {
            int l = idx * 2 + 1;
            if (l >= sz) {
                break;
            }
            int s = (l + 1 < sz && nw[heap[l + 1]] < nw[heap[l]]) ? l + 1 : l;
            if (nw[heap[s]] < nw[heap[idx]]) {
                int tmp = heap[idx];
                heap[idx] = heap[s];
                heap[s] = tmp;
                idx = s;
            } else {
                break;
            }
        }
    }

    private static int run(int[] syms, int count) {
        int k = Math.min(Math.max(0, count), syms.length);
        int[] freqs = new int[256];
        for (int i = 0; i < k; i++) {
            freqs[syms[i]]++;
        }
        int[] nw = new int[512];
        int[] nsym = new int[512];
        int[] nl = new int[512];
        int[] nr = new int[512];
        int[] heap = new int[256];
        int np = 0;
        int hsz = 0;
        for (int i = 0; i < 256; i++) {
            int f = freqs[i];
            if (f > 0) {
                nw[np] = f;
                nsym[np] = i;
                nl[np] = -1;
                nr[np] = -1;
                heap[hsz] = np++;
                hufUp(nw, heap, hsz);
                hsz++;
            }
        }
        while (hsz > 1) {
            int a = heap[0];
            hsz--;
            heap[0] = heap[hsz];
            if (hsz > 0) {
                hufDown(nw, heap, hsz, 0);
            }
            int b = heap[0];
            hsz--;
            heap[0] = heap[hsz];
            if (hsz > 0) {
                hufDown(nw, heap, hsz, 0);
            }
            nw[np] = nw[a] + nw[b];
            nsym[np] = -1;
            nl[np] = a;
            nr[np] = b;
            heap[hsz] = np++;
            hufUp(nw, heap, hsz);
            hsz++;
        }
        long bits = (hsz == 1) ? hufWsum(nw, nsym, nl, nr, heap[0], 0L) : 0L;
        for (int i = 0; i < 256; i++) {
            bits = (bits * 3L + freqs[i]) % MOD;
        }
        return (int) bits;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int[] syms = buildSyms(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(syms, count);
        };
    }
}
