package ffi.Test.EitherTraverse1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class EitherTraverse1000FFICheatcodeFfi {
    private EitherTraverse1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] xs = new int[n];
        for (int i = 0; i < n; i++) {
            xs[i] = i + 1;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int[] out1 = new int[count];
            boolean ok1 = true;
            for (int i = 0; i < count; i++) {
                if (xs[i] > 2000) {
                    ok1 = false;
                    break;
                }
                out1[i] = xs[i] * 3 + 1;
            }
            int s1 = -1;
            if (ok1) {
                s1 = 0;
                for (int i = 0; i < count; i++) {
                    s1 = (s1 + out1[i]) % 1000003;
                }
            }
            boolean ok2 = true;
            for (int i = 0; i < count; i++) {
                if (xs[i] > 950) {
                    ok2 = false;
                    break;
                }
            }
            return s1 + (ok2 ? count : 77);
        };
    }
}
