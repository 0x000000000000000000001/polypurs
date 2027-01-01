package ffi.Test.NumMatMul24;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumMatMul24FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private NumMatMul24FFICheatcodeFfi() {}

    private static int run(int n, double[] a, double[] b) {
        if (a.length < n * n || b.length < n * n) {
            return 0;
        }
        double[] c = new double[n * n];
        for (int i = 0; i < n; i++) {
            int rowI = i * n;
            for (int k = 0; k < n; k++) {
                double aik = a[rowI + k];
                int rowK = k * n;
                for (int j = 0; j < n; j++) {
                    c[rowI + j] += aik * b[rowK + j];
                }
            }
        }
        double s = 0.0;
        for (int i = 0; i < c.length; i++) {
            s += c[i];
        }
        return (int) Math.floorMod((long) Math.floor(s * 10.0), MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n0 = Math.max(0, size);
        int total = n0 * n0;
        final double[] a = new double[total];
        final double[] b = new double[total];
        for (int i = 0; i < total; i++) {
            a[i] = Math.floorMod(i * 13 + 5, 23) * 0.25;
            b[i] = Math.floorMod(i * 19 + 7, 29) * 0.25;
        }
        return countObj -> {
            int k = Math.min(Math.max(0, (Integer) countObj), n0);
            return run(k, a, b);
        };
    }
}
