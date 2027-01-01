package ffi.Test.ArrayEqNeqLast10000;

import java.util.function.Function;

public final class ArrayEqNeqLast10000FFICheatcodeFfi {
    private ArrayEqNeqLast10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] left = new int[n];
        final int[] right = new int[n];
        for (int i = 0; i < n; i++) {
            left[i] = i + 1;
            right[i] = i + 1;
        }
        if (n > 0) right[n - 1] = n + 1;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), left.length);
            for (int i = 0; i < count; i++) {
                if (left[i] != right[i]) return 0;
            }
            return 1;
        };
    }
}
