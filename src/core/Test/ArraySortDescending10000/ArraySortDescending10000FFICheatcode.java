package ffi.Test.ArraySortDescending10000;

import java.util.Arrays;
import java.util.function.Function;

public final class ArraySortDescending10000FFICheatcodeFfi {
    private ArraySortDescending10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) input[i] = n - i;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            int[] result = Arrays.copyOf(input, count);
            Arrays.sort(result);
            int total = 0;
            for (int i = 0; i < count; i++) {
                total += (1 + (i & 1)) * result[i];
            }
            return total;
        };
    }
}
