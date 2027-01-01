package ffi.Test.UnfoldableUnfoldrRange10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class UnfoldableUnfoldrRange10000FFICheatcodeFfi {
    private UnfoldableUnfoldrRange10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int[] arr = new int[count];
            for (int i = 0; i < count; i++) {
                arr[i] = i + 1;
            }
            int total = 0;
            for (int i = 0; i < count; i++) {
                total += (1 + (i & 1)) * arr[i];
            }
            return total;
        };
    }
}
