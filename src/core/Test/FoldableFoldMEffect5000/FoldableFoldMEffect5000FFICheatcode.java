package ffi.Test.FoldableFoldMEffect5000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class FoldableFoldMEffect5000FFICheatcodeFfi {
    private FoldableFoldMEffect5000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] xs = new int[n];
        for (int i = 0; i < n; i++) {
            xs[i] = (i * 23 + 7) % 997;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int ref = 0;
            for (int i = 0; i < count; i++) {
                ref = (ref + i * 3) % 1000003;
            }
            for (int i = 0; i < count; i++) {
                ref = (ref + xs[i]) % 1000003;
            }
            int eRes = 0;
            for (int i = 0; i < count; i++) {
                int x = xs[i];
                if (x < 0) {
                    eRes = -1;
                    break;
                }
                eRes = (eRes + x * 5) % 1000003;
            }
            int effRes = 0;
            int r17 = ref % 17;
            for (int i = 0; i < count; i++) {
                effRes = (effRes + xs[i] + r17) % 1000003;
            }
            return (eRes + effRes + ref) % 1000003;
        };
    }
}
