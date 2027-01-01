package ffi.Test.DpEditDistance80;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DpEditDistance80FFICheatcodeFfi {
    private DpEditDistance80FFICheatcodeFfi() {}

    private static int[] mkCodes(int seed, int len) {
        int n = Math.max(0, len);
        int[] out = new int[n];
        for (int i = 0; i < n; i++) {
            out[i] = 97 + (i * seed + 7) % 13;
        }
        return out;
    }

    private static int editDist(int[] a, int[] b, int k) {
        int[] prev = new int[k + 1];
        int[] curr = new int[k + 1];
        for (int j = 0; j <= k; j++) {
            prev[j] = j;
        }
        for (int i = 1; i <= k; i++) {
            curr[0] = i;
            int ca = a[i - 1];
            for (int j = 1; j <= k; j++) {
                int diag = prev[j - 1];
                if (ca == b[j - 1]) {
                    curr[j] = diag;
                } else {
                    int up = prev[j];
                    int left = curr[j - 1];
                    int mn = diag < up ? diag : up;
                    if (left < mn) {
                        mn = left;
                    }
                    curr[j] = 1 + mn;
                }
            }
            int[] tmp = prev;
            prev = curr;
            curr = tmp;
        }
        return prev[k];
    }

    public static Function<Object, Object> makeAction(int size) {
        int len = Math.max(0, size);
        final int[] a = mkCodes(5, len);
        final int[] b = mkCodes(9, len);
        final int[] c = mkCodes(11, len);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), a.length);
            int d1 = editDist(a, b, k);
            int d2 = editDist(b, c, k);
            int d3 = editDist(a, c, k);
            return d1 * 10000 + d2 * 100 + d3;
        };
    }
}
