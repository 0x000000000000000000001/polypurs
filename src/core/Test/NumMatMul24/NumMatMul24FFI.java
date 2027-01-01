package ffi.Test.NumMatMul24;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumMatMul24FFIFfi {
    private static final long MOD = 1_000_003L;

    private NumMatMul24FFIFfi() {}

    private static int run(int n, List<Double> a, List<Double> b) {
        if (a.size() < n * n || b.size() < n * n) {
            return 0;
        }
        List<Double> c = IntStream.range(0, n)
            .boxed()
            .flatMap(i -> IntStream.range(0, n).mapToObj(j -> {
                double acc = 0.0;
                int row = i * n;
                for (int k = 0; k < n; k++) {
                    acc += a.get(row + k) * b.get(k * n + j);
                }
                return acc;
            }))
            .toList();
        double s = 0.0;
        for (double v : c) {
            s += v;
        }
        return (int) Math.floorMod((long) Math.floor(s * 10.0), MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n0 = Math.max(0, size);
        int total = n0 * n0;
        final List<Double> a = IntStream.range(0, total)
            .mapToObj(i -> Math.floorMod(i * 13 + 5, 23) * 0.25)
            .toList();
        final List<Double> b = IntStream.range(0, total)
            .mapToObj(i -> Math.floorMod(i * 19 + 7, 29) * 0.25)
            .toList();
        return countObj -> {
            int k = Math.min(Math.max(0, (Integer) countObj), n0);
            return run(k, a, b);
        };
    }
}
