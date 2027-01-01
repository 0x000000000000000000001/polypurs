package ffi.Test.ArrayPartitionSpan5000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class ArrayPartitionSpan5000FFICheatcodeFfi {
    private ArrayPartitionSpan5000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] xs = new int[n];
        for (int i = 0; i < n; i++) {
            xs[i] = (i * 41 + 7) % 5000;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int s1 = 0;
            int yesIdx = 0;
            int s2 = 0;
            int restLen = 0;
            boolean spanOpen = true;
            for (int i = 0; i < count; i++) {
                int x = xs[i];
                if (x % 3 == 0) {
                    s1 = (s1 + ((x + yesIdx * 2) % 1000003)) % 1000003;
                    yesIdx++;
                } else if (spanOpen && x < 4500) {
                    s2 = (s2 + x) % 1000003;
                } else {
                    spanOpen = false;
                    restLen++;
                }
            }
            return (s1 + s2 + restLen) % 1000003;
        };
    }
}
