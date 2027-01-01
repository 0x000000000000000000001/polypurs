package ffi.Test.TailRecMEffect10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TailRecMEffect10000FFICheatcodeFfi {
    private TailRecMEffect10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int v = 1;
            for (int i = 0; i < count; i++) {
                v = (v * 3 + i + 7) % 1000003;
            }
            return v;
        };
    }
}
