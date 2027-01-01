package ffi.Test.ListPipeline10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class ListPipeline10000FFICheatcodeFfi {
    private ListPipeline10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int m = count / 2;
            int[] arr = new int[m];
            for (int i = 0; i < m; i++) {
                arr[i] = ((i + 1) * 6 + 1) % 1000003;
            }
            int acc = 0;
            for (int i = 0; i < m; i++) {
                acc = (acc + ((arr[i] + arr[m - 1 - i]) % 1000003)) % 1000003;
            }
            return acc;
        };
    }
}
