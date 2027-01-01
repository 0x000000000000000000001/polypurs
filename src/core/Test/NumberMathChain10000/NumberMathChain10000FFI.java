package ffi.Test.NumberMathChain10000;

import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class NumberMathChain10000FFIFfi {
    private NumberMathChain10000FFIFfi() {}

    private static double term(int i) {
        double x = i * 0.001 + 1.0;
        return Math.sqrt(Math.abs(Math.sin(x)) + Math.abs(Math.cos(x)) + 1.0);
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            double total = IntStream.range(0, count)
                .mapToDouble(NumberMathChain10000FFIFfi::term)
                .reduce(0.0, Double::sum);
            return (int) Math.floor(total * 100.0);
        };
    }
}
