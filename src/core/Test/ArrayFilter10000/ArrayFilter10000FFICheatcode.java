package ffi.Test.ArrayFilter10000;

import java.util.function.Function;

public final class ArrayFilter10000FFICheatcodeFfi {
    private ArrayFilter10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) input[i] = i + 1;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            int[] result = new int[count];
            int len = 0;
            for (int i = 0; i < count; i++) {
                int v = input[i];
                if ((v & 1) == 0) result[len++] = v;
            }
            int total = 0;
            for (int i = 0; i < len; i++) {
                total += (1 + (i & 1)) * result[i];
            }
            return total;
        };
    }
}
