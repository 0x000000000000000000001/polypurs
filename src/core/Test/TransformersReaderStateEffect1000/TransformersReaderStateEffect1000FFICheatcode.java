package ffi.Test.TransformersReaderStateEffect1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TransformersReaderStateEffect1000FFICheatcodeFfi {
    private TransformersReaderStateEffect1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int st = 1;
            int ref = 7;
            final int mul = 1103515245;
            final int bias = 12345;
            final int mask = 1048575;
            for (int i = 0; i < count; i++) {
                st = (st * mul + bias + i) & mask;
                if ((i & 3) == 0) {
                    ref = (ref + st) & mask;
                }
            }
            return (st + ref) & mask;
        };
    }
}
