package ffi.Test.FunctionsUncurriedFn5Loop10000;

import java.util.function.Function;

// FP-style native Java implementation; uncurried 5-arg function value prepared once in makeAction.
public final class FunctionsUncurriedFn5Loop10000FFIFfi {
    private FunctionsUncurriedFn5Loop10000FFIFfi() {}

    @FunctionalInterface
    private interface Fn5 {
        int apply(int a, int b, int c, int d, int e);
    }

    private static int apply5(Fn5 f, int a, int b, int c, int d, int e) {
        return f.apply(a, b, c, d, e);
    }

    public static Function<Object, Object> makeAction(int size) {
        final Fn5 calc5 = (a, b, c, d, e) -> (a * 3 + b * 2 + c - d + e) % 1000003;
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 1;
            for (int i = 0; i < count; i++) {
                acc = apply5(calc5, acc, i + 1, i % 17, i % 7, (i % 13) + 1);
            }
            return acc;
        };
    }
}
