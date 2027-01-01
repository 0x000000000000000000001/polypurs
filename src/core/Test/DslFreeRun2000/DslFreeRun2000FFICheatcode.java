package ffi.Test.DslFreeRun2000;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DslFreeRun2000FFICheatcodeFfi {
    private static final int MOD = 1_000_003;

    private DslFreeRun2000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int n = Math.max(0, (Integer) countObj);
            long st = 17;
            long em = 0;
            for (int x = 0; x < n; x++) {
                st = (st + (long) x * 3 + 7) % MOD;
                if ((x & 3) == 0) {
                    em = (em * 31 + st) % MOD;
                }
            }
            return (int) ((st * 7 + em) % MOD);
        };
    }
}
