package ffi.Test.PureMutualRec1000;

import java.util.function.Function;

public final class PureMutualRec1000FFIFfi {
    private PureMutualRec1000FFIFfi() {}

    private static int stepA(int n, int acc) {
        return n == 0 ? acc : stepB(n - 1, (acc + n) % 1000003);
    }

    private static int stepB(int n, int acc) {
        return n == 0 ? acc : stepC(n - 1, (acc + n * 2 + 1) % 1000003);
    }

    private static int stepC(int n, int acc) {
        return n == 0 ? acc : stepA(n - 1, (acc + (n % 17) + 3) % 1000003);
    }

    private static int runRounds(int rounds, int depth, int total) {
        return rounds == 0 ? total : runRounds(rounds - 1, depth, total + stepA(depth, rounds));
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            return runRounds(10, count, 0);
        };
    }
}
