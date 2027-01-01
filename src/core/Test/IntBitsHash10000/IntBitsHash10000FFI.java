package ffi.Test.IntBitsHash10000;

import java.util.List;
import java.util.function.Function;
import java.util.function.IntBinaryOperator;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class IntBitsHash10000FFIFfi {
    private IntBitsHash10000FFIFfi() {}

    private static int jsMul(int a, int b) {
        return (int) (long) ((double) a * (double) b);
    }

    private static int mix32(int h, int x) {
        int h1 = jsMul(h ^ x, 16777619);
        int h2 = (h1 << 13) | (h1 >>> 19);
        return (jsMul(h2, 5) + 386429219) ^ (h2 >>> 16);
    }

    private static int foldl(IntBinaryOperator f, int init, List<Integer> xs) {
        int acc = init;
        for (int x : xs) {
            acc = f.applyAsInt(acc, x);
        }
        return acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> xs = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> jsMul(i, -1640531535) ^ (i * 31 + 17))
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> slice = count == xs.size() ? xs : xs.subList(0, count);
            int h = foldl(IntBitsHash10000FFIFfi::mix32, -2128831035, slice);
            return h & 2147483647;
        };
    }
}
