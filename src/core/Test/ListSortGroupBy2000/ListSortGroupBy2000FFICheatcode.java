package ffi.Test.ListSortGroupBy2000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class ListSortGroupBy2000FFICheatcodeFfi {
    private ListSortGroupBy2000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] xs = new int[n];
        for (int i = 0; i < n; i++) {
            xs[i] = ((i + 1) * 73 + 19) % 199;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int[] buf = Arrays.copyOf(xs, count);
            Arrays.sort(buf);
            int acc = 0;
            int i = 0;
            while (i < count) {
                int v = buf[i];
                int j = i + 1;
                while (j < count && buf[j] == v) {
                    j++;
                }
                acc = (acc * 31 + v * (j - i)) % 1000003;
                i = j;
            }
            return acc;
        };
    }
}
