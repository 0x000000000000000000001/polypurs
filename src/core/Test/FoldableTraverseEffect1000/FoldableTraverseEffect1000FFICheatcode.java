package ffi.Test.FoldableTraverseEffect1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class FoldableTraverseEffect1000FFICheatcodeFfi {
    private FoldableTraverseEffect1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) {
            input[i] = i + 1;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int[] out = new int[count];
            int acc = 0;
            for (int i = 0; i < count; i++) {
                acc += input[i];
                out[i] = acc;
            }
            int total = 0;
            for (int i = 0; i < count; i++) {
                total += (1 + (i & 1)) * out[i];
            }
            return total;
        };
    }
}
