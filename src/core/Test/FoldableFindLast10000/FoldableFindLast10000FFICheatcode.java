package ffi.Test.FoldableFindLast10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class FoldableFindLast10000FFICheatcodeFfi {
    private FoldableFindLast10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) {
            input[i] = i + 1;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int a = 0;
            for (int i = 0; i < count; i++) {
                if (input[i] == 9999) {
                    a = input[i];
                    break;
                }
            }
            int b = -1;
            for (int i = 0; i < count; i++) {
                if (input[i] == -1) {
                    b = input[i];
                    break;
                }
            }
            return a + b;
        };
    }
}
