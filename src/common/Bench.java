package ffi;

import java.util.Locale;
import java.util.function.Function;
import java.util.function.Supplier;

public final class BenchFfi {
    private static volatile Object benchmarkInput;
    private static volatile Object benchmarkResult;

    public static double benchNow() {
        return System.nanoTime() / 1000.0;
    }

    public static Object opaque(Object a) {
        benchmarkInput = a;
        return benchmarkInput;
    }

    public static String formatNumber(double n) {
        return String.format(Locale.US, "%.6f", n);
    }

    public static Function<Object, Object> nativeBenchmark(Function<Object, Object> action) {
        return action;
    }

    public static double measureBatch(int count, int expected, Object action) {
        Supplier<?> act = (Supplier<?>) action;
        Object result = null;
        long start = System.nanoTime();
        for (int i = 0; i < count; i++) {
            result = act.get();
            benchmarkResult = result;
        }
        double elapsed = (System.nanoTime() - start) / 1000.0;
        if (result == null || ((Number) result).intValue() != expected) {
            throw new IllegalStateException("Unstable benchmark result");
        }
        return elapsed / count;
    }
}
