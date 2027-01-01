package ffi.Test.LazyChain100;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class LazyChain100FFICheatcodeFfi {
    private LazyChain100FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int total = 0;
            for (int r = 10; r > 0; r--) {
                int x = r;
                for (int k = count; k > 0; k--) {
                    x = (x + k) % 1000003;
                    x = (x * 2 + 1) % 1000003;
                    x = (x + k) % 1000003;
                }
                total += x;
            }
            return total;
        };
    }
}
