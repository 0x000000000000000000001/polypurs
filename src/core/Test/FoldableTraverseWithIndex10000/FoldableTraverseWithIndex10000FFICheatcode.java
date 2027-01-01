package ffi.Test.FoldableTraverseWithIndex10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class FoldableTraverseWithIndex10000FFICheatcodeFfi {
    private FoldableTraverseWithIndex10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) {
            input[i] = i + 1;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int[] out = new int[count];
            for (int i = 0; i < count; i++) {
                int x = input[i];
                if (x <= 0) {
                    return -1;
                }
                out[i] = x + (i % 7);
            }
            int total = 0;
            for (int i = 0; i < count; i++) {
                total += (1 + (i & 1)) * out[i];
            }
            return total;
        };
    }
}
