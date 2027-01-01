package ffi.Test.ArraySTPush10000;

import java.util.Arrays;
import java.util.function.Function;

public final class ArraySTPush10000FFICheatcodeFfi {
    private ArraySTPush10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            int[] arr = new int[16];
            int len = 0;
            for (int i = 1; i <= count; i++) {
                if (len == arr.length) {
                    arr = Arrays.copyOf(arr, arr.length * 2);
                }
                arr[len++] = i;
            }
            int total = 0;
            for (int i = 0; i < len; i++) {
                total += (1 + (i & 1)) * arr[i];
            }
            return total;
        };
    }
}
