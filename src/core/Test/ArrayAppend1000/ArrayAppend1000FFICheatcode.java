package ffi.Test.ArrayAppend1000;

import java.util.function.Function;

public final class ArrayAppend1000FFICheatcodeFfi {
    private ArrayAppend1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] left = new int[n];
        final int[] right = new int[n];
        for (int i = 0; i < n; i++) {
            left[i] = i + 1;
            right[i] = n + i + 1;
        }
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), left.length);
            int[] result = new int[count * 2];
            System.arraycopy(left, 0, result, 0, count);
            System.arraycopy(right, 0, result, count, count);
            int total = 0;
            for (int i = 0; i < result.length; i++) {
                total += (1 + (i & 1)) * result[i];
            }
            return total;
        };
    }
}
