package ffi.Test.ArrayZipUnzip10000;

import java.util.function.Function;

public final class ArrayZipUnzip10000FFICheatcodeFfi {
    private ArrayZipUnzip10000FFICheatcodeFfi() {}

    private static final class Pair {
        final int first;
        final int second;

        Pair(int first, int second) {
            this.first = first;
            this.second = second;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] xs = new int[n];
        final int[] ys = new int[n];
        for (int i = 0; i < n; i++) {
            int v = i + 1;
            xs[i] = v;
            ys[i] = (v % 500) + 1;
        }
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), xs.length);
            Pair[] zipped = new Pair[count];
            for (int i = 0; i < count; i++) {
                zipped[i] = new Pair(xs[i], ys[i]);
            }
            int[] left = new int[count];
            int[] right = new int[count];
            for (int i = 0; i < count; i++) {
                left[i] = zipped[i].first;
                right[i] = zipped[i].second;
            }
            int total = 0;
            for (int i = 0; i < count; i++) {
                total += (1 + (i & 1)) * (left[i] + right[i]);
            }
            return total;
        };
    }
}
