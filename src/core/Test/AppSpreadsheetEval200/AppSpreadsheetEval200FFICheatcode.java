package ffi.Test.AppSpreadsheetEval200;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class AppSpreadsheetEval200FFICheatcodeFfi {
    private AppSpreadsheetEval200FFICheatcodeFfi() {}

    private static long evalCell(int idx, long[] vals, boolean[] done) {
        if (done[idx]) {
            return vals[idx];
        }
        long v;
        if (idx < 20) {
            v = 3L + ((long) idx * 11L + 5L) % 47L;
        } else {
            switch (idx % 5) {
                case 0 -> {
                    long a = evalCell(idx - 1, vals, done);
                    long b = (evalCell(idx - 7, vals, done) * 3L) % 1_000_003L;
                    v = (a + b) % 1_000_003L;
                }
                case 1 -> {
                    int lo = idx > 8 ? idx - 8 : 0;
                    long s = 0L;
                    for (int k = lo; k < idx; k++) {
                        s = (s + evalCell(k, vals, done)) % 1_000_003L;
                    }
                    v = s;
                }
                case 2 -> {
                    long c = evalCell(idx - 3, vals, done);
                    if ((c & 1L) == 0L) {
                        v = (evalCell(idx - 2, vals, done) + 11L) % 1_000_003L;
                    } else {
                        v = (evalCell(idx - 5, vals, done) * 2L) % 1_000_003L;
                    }
                }
                case 3 -> {
                    long a = evalCell((idx * 3) % idx, vals, done);
                    long b = (evalCell(idx - 1, vals, done) + 1L) % 1_000_003L;
                    v = (a * b) % 1_000_003L;
                }
                default -> {
                    int lo = idx > 5 ? idx - 5 : 0;
                    long s = 0L;
                    for (int k = lo; k < idx; k++) {
                        s = (s + evalCell(k, vals, done)) % 1_000_003L;
                    }
                    v = (s + evalCell(idx - 9, vals, done)) % 1_000_003L;
                }
            }
        }
        vals[idx] = v;
        done[idx] = true;
        return v;
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int n = Math.max(0, ((Integer) arg).intValue());
            long[] vals = new long[n];
            boolean[] done = new boolean[n];
            long acc = 0L;
            for (int i = 0; i < n; i++) {
                acc = (acc * 7L + evalCell(i, vals, done)) % 1_000_003L;
            }
            return (int) acc;
        };
    }
}
