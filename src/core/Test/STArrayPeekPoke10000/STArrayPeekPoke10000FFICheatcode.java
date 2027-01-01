package ffi.Test.STArrayPeekPoke10000;

import java.util.Arrays;
import java.util.function.Function;

public final class STArrayPeekPoke10000FFICheatcodeFfi {
    private STArrayPeekPoke10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) input[i] = i + 1;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            int[] arr = Arrays.copyOf(input, count);
            for (int i = 0; i < count; i++) {
                arr[i] = arr[i] + 1;
            }
            int total = 0;
            for (int i = 0; i < count; i++) {
                total += (1 + (i & 1)) * arr[i];
            }
            return total;
        };
    }
}
