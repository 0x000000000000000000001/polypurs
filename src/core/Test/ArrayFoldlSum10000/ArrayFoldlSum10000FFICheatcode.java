package ffi.Test.ArrayFoldlSum10000;

import java.util.function.Function;

public final class ArrayFoldlSum10000FFICheatcodeFfi {
    private ArrayFoldlSum10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) input[i] = i + 1;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            int total = 0;
            for (int i = 0; i < count; i++) total += input[i];
            return total;
        };
    }
}
