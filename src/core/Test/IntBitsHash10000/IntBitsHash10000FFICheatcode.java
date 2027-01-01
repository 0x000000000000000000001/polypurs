package ffi.Test.IntBitsHash10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class IntBitsHash10000FFICheatcodeFfi {
    private IntBitsHash10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] xs = new int[n];
        for (int i = 0; i < n; i++) {
            int prod = (int) (long) ((double) i * -1640531535.0);
            xs[i] = prod ^ (i * 31 + 17);
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int h = -2128831035;
            for (int i = 0; i < count; i++) {
                int h1 = (int) (long) ((double) (h ^ xs[i]) * 16777619.0);
                int h2 = (h1 << 13) | (h1 >>> 19);
                int h2Mul5 = (int) (long) ((double) h2 * 5.0);
                h = (h2Mul5 + 386429219) ^ (h2 >>> 16);
            }
            return h & 2147483647;
        };
    }
}
