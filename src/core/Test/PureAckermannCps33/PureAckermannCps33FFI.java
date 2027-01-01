package ffi.Test.PureAckermannCps33;

import java.util.function.Function;

public final class PureAckermannCps33FFIFfi {
    private PureAckermannCps33FFIFfi() {}

    private static <R> R ackCps(int m, int n, Function<Integer, R> k) {
        if (m == 0) return k.apply(n + 1);
        if (n == 0) return ackCps(m - 1, 1, k);
        return ackCps(m, n - 1, v -> ackCps(m - 1, v, k));
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = ((Number) countObj).intValue();
            return ackCps(count, 3, x -> x);
        };
    }
}
