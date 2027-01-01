package ffi.Test.NumDotProduct5000;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumDotProduct5000FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private NumDotProduct5000FFICheatcodeFfi() {}

    private static double cDotNorm(double[] a, double[] b, int n) {
        double dot = 0.0;
        double sx = 0.0;
        double sy = 0.0;
        for (int i = 0; i < n; i++) {
            double ai = a[i];
            double bi = b[i];
            dot += ai * bi;
            sx += ai * ai;
            sy += bi * bi;
        }
        return dot / (Math.sqrt(sx) * Math.sqrt(sy) + 1.0) + dot * 0.001;
    }

    private static double cTaxed(double rate, double[] a, int n) {
        double acc = 0.0;
        for (int i = 0; i < n; i++) {
            acc += a[i] * rate + 0.25;
        }
        return acc;
    }

    private static int run(double[] a, double[] b, int count) {
        int n = Math.min(Math.max(0, count), a.length);
        double r1 = cDotNorm(a, b, n);
        double r2 = cDotNorm(b, a, n);
        double r3 = cTaxed(1.07, a, n) + cTaxed(1.13, b, n);
        long floored = (long) Math.floor((r1 + r2 + r3 * 0.01) * 100.0);
        return (int) Math.floorMod(floored, MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        int n = Math.max(0, size);
        final double[] xs = new double[n];
        final double[] ys = new double[n];
        for (int i = 0; i < n; i++) {
            xs[i] = Math.floorMod(i * 17 + 3, 97) * 0.125 + 0.5;
            ys[i] = Math.floorMod(i * 31 + 7, 89) * 0.125 + 0.25;
        }
        return countObj -> {
            int count = (Integer) countObj;
            return run(xs, ys, count);
        };
    }
}
