package ffi.Test.TailRecMEither10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TailRecMEither10000FFICheatcodeFfi {
    private TailRecMEither10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int a = 1;
            int b = 2;
            for (int i = 0; i < count; i++) {
                if (a < 0) {
                    return -1;
                }
                int na = (a + b + i) % 1000003;
                int nb = (b * 3 + a + 1) % 1000003;
                a = na;
                b = nb;
            }
            return (a * 7 + b * 13) % 1000003;
        };
    }
}
