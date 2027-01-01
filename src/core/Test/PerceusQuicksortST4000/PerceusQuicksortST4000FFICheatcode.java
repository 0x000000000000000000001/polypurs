package ffi.Test.PerceusQuicksortST4000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusQuicksortST4000FFICheatcodeFfi {
    private static final int MOD = 1_000_003;

    private PerceusQuicksortST4000FFICheatcodeFfi() {}

    private static int[] buildInput(int size) {
        int n = Math.max(0, size);
        int[] out = new int[n];
        int seed = 12345;
        for (int i = 0; i < n; i++) {
            seed = (seed * 11035 + 12345) % 65521;
            out[i] = seed;
        }
        return out;
    }

    private static void qsort(int[] a, int lo, int hi) {
        if (lo >= hi) {
            return;
        }
        int mid = (lo + hi) >>> 1;
        int pivot = a[mid];
        a[mid] = a[hi];
        a[hi] = pivot;
        int i = lo;
        for (int j = lo; j < hi; j++) {
            int vj = a[j];
            if (vj <= pivot) {
                a[j] = a[i];
                a[i] = vj;
                i++;
            }
        }
        a[hi] = a[i];
        a[i] = pivot;
        qsort(a, lo, i - 1);
        qsort(a, i + 1, hi);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int[] input = buildInput(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), input.length);
            int[] buf = Arrays.copyOf(input, k);
            if (k > 1) {
                qsort(buf, 0, k - 1);
            }
            long acc = 0;
            for (int i = 0; i < k; i++) {
                acc = (acc * 31 + buf[i] + i) % MOD;
            }
            return (int) acc;
        };
    }
}
