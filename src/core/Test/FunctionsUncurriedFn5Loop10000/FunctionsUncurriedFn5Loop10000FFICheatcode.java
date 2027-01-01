package ffi.Test.FunctionsUncurriedFn5Loop10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class FunctionsUncurriedFn5Loop10000FFICheatcodeFfi {
    private FunctionsUncurriedFn5Loop10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 1;
            for (int i = 0; i < count; i++) {
                acc = (acc * 3 + (i + 1) * 2 + (i % 17) - (i % 7) + (i % 13) + 1) % 1000003;
            }
            return acc;
        };
    }
}
