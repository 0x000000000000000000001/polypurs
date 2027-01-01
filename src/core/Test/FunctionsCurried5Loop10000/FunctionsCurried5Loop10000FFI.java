package ffi.Test.FunctionsCurried5Loop10000;

import java.util.function.Function;
import java.util.function.IntFunction;
import java.util.function.IntUnaryOperator;

// FP-style native Java implementation; curried function fixture is prepared once in makeAction.
public final class FunctionsCurried5Loop10000FFIFfi {
    private FunctionsCurried5Loop10000FFIFfi() {}

    private static IntFunction<IntFunction<IntFunction<IntFunction<IntUnaryOperator>>>> calc5() {
        return a -> b -> c -> d -> e -> (a * 3 + b * 2 + c - d + e) % 1000003;
    }

    public static Function<Object, Object> makeAction(int size) {
        final IntFunction<IntFunction<IntFunction<IntFunction<IntUnaryOperator>>>> f = calc5();
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 1;
            for (int i = 0; i < count; i++) {
                acc = f.apply(acc)
                    .apply(i + 1)
                    .apply(i % 17)
                    .apply(i % 7)
                    .applyAsInt((i % 13) + 1);
            }
            return acc;
        };
    }
}
