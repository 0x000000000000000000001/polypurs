package ffi.Test.TraverseMaybeFailLast1000;

import java.util.function.Function;

public final class TraverseMaybeFailLast1000FFICheatcodeFfi {
    private TraverseMaybeFailLast1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) input[i] = i + 1;
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            int rejected = count;
            int[] result = new int[count];
            boolean valid = true;
            for (int i = 0; i < count; i++) {
                int value = input[i];
                if (value == rejected) valid = false;
                result[i] = value + 1;
            }
            if (!valid) return -1;
            int total = 0;
            for (int i = 0; i < count; i++) {
                total += (1 + (i & 1)) * result[i];
            }
            return total;
        };
    }
}
