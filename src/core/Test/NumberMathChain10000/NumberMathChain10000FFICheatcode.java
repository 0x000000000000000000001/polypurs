package ffi.Test.NumberMathChain10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class NumberMathChain10000FFICheatcodeFfi {
    private NumberMathChain10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            double acc = 0.0;
            for (int i = 0; i < count; i++) {
                double x = i * 0.001 + 1.0;
                acc += Math.sqrt(Math.abs(Math.sin(x)) + Math.abs(Math.cos(x)) + 1.0);
            }
            return (int) Math.floor(acc * 100.0);
        };
    }
}
