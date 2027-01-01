package ffi.Test.NumDotProduct5000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumDotProduct5000FFIFfi {
    private static final long MOD = 1_000_003L;

    private NumDotProduct5000FFIFfi() {}

    private record Triple(double dot, double sx, double sy) {}

    private static double dotAndNorm(List<Double> xs, List<Double> ys, int n) {
        Triple t = new Triple(0.0, 0.0, 0.0);
        for (int i = 0; i < n; i++) {
            double a = xs.get(i);
            double b = ys.get(i);
            t = new Triple(t.dot() + a * b, t.sx() + a * a, t.sy() + b * b);
        }
        return t.dot() / (Math.sqrt(t.sx()) * Math.sqrt(t.sy()) + 1.0) + t.dot() * 0.001;
    }

    private static double taxedSum(double rate, List<Double> xs, int n) {
        double acc = 0.0;
        for (int i = 0; i < n; i++) {
            acc = acc + xs.get(i) * rate + 0.25;
        }
        return acc;
    }

    private static int run(List<Double> a, List<Double> b, int count) {
        int n = Math.min(Math.max(0, count), a.size());
        double r1 = dotAndNorm(a, b, n);
        double r2 = dotAndNorm(b, a, n);
        double r3 = taxedSum(1.07, a, n) + taxedSum(1.13, b, n);
        long floored = (long) Math.floor((r1 + r2 + r3 * 0.01) * 100.0);
        return (int) Math.floorMod(floored, MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        int n = Math.max(0, size);
        final List<Double> xs = IntStream.range(0, n)
            .mapToObj(i -> Math.floorMod(i * 17 + 3, 97) * 0.125 + 0.5)
            .toList();
        final List<Double> ys = IntStream.range(0, n)
            .mapToObj(i -> Math.floorMod(i * 31 + 7, 89) * 0.125 + 0.25)
            .toList();
        return countObj -> {
            int count = (Integer) countObj;
            return run(xs, ys, count);
        };
    }
}
