package ffi.Test.ArrayMap10000;

import java.util.function.Function;

public final class ArrayMap10000FFICheatcodeFfi {
    private ArrayMap10000FFICheatcodeFfi() {}

    private static int weightedChecksum(int[] values, int len) {
        int total = 0;
        for (int i = 0; i < len; i++) {
            total += (1 + (i & 1)) * values[i];
        }
        return total;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) input[i] = i + 1;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            int[] result = new int[count];
            for (int i = 0; i < count; i++) result[i] = input[i] + 1;
            return weightedChecksum(result, count);
        };
    }
}
