package ffi.Test.FoldStream2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class FoldStream2000FFICheatcodeFfi {
    private FoldStream2000FFICheatcodeFfi() {}

    private static int psMod(long a, int b) {
        int r = (int) (a % b);
        return r < 0 ? r + b : r;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int rounds = 40;
        return arg -> {
            int len = ((Integer) arg).intValue();
            int acc = 0;
            for (int r = 0; r < rounds; r++) {
                int sum = 0;
                int count = 0;
                int wIdx = 0;
                int wAcc = 0;
                boolean empty = true;
                int lo = 0;
                int hi = 0;

                for (int k = 0; k < len; k++) {
                    int v = psMod((long) k * 13L + acc + 7L, 1009);
                    if (v % 3 == 0 || v % 7 == 0) {
                        continue;
                    }
                    int a = psMod((long) v * 5L + 11L, 10_007);
                    sum = psMod((long) sum + a, 1_000_003);
                    count++;
                    wAcc = psMod((long) wAcc + (long) a * ((wIdx % 17) + 1L), 1_000_003);
                    wIdx++;
                    if (empty) {
                        empty = false;
                        lo = a;
                        hi = a;
                    } else {
                        if (a < lo) {
                            lo = a;
                        }
                        if (a > hi) {
                            hi = a;
                        }
                    }
                }
                int res = psMod(
                    (long) sum + (long) count * 17L + (long) wAcc * 3L + (long) (hi - lo),
                    1_000_003
                );
                acc = psMod((long) acc + res, 1_000_003);
            }
            return acc;
        };
    }
}
