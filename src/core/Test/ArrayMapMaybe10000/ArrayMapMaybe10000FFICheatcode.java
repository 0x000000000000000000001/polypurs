package ffi.Test.ArrayMapMaybe10000;

import java.util.function.Function;

public final class ArrayMapMaybe10000FFICheatcodeFfi {
    private ArrayMapMaybe10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) input[i] = i + 1;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            int[] out = new int[count];
            int len = 0;
            for (int i = 0; i < count; i++) {
                int x = input[i];
                if (x % 3 != 0) out[len++] = x * 2 + 1;
            }
            int total = 0;
            for (int i = 0; i < len; i++) {
                total += (1 + (i & 1)) * out[i];
            }
            return total;
        };
    }
}
