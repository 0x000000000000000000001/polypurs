package ffi.Test.PurePatternMatch10000;

import java.util.function.Function;

public final class PurePatternMatch10000FFICheatcodeFfi {
    private PurePatternMatch10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] tags = new int[n];
        final int[] a = new int[n];
        final int[] b = new int[n];
        final int[] c = new int[n];
        for (int i = 0; i < n; i++) {
            int t = i % 6;
            tags[i] = t;
            switch (t) {
                case 0 -> a[i] = i % 97;
                case 1 -> a[i] = i % 53;
                case 2 -> { a[i] = i % 41; b[i] = i % 29; }
                case 3 -> { a[i] = i % 83; b[i] = i % 19; }
                case 4 -> { a[i] = i % 17; b[i] = (i % 13) + 1; }
                default -> { a[i] = i % 3; b[i] = i % 61; c[i] = i % 37; }
            }
        }
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), tags.length);
            int acc = 0;
            for (int i = 0; i < count; i++) {
                switch (tags[i]) {
                    case 0 -> acc += a[i];
                    case 1 -> acc -= a[i];
                    case 2 -> acc += a[i] + b[i];
                    case 3 -> acc += a[i] - b[i];
                    case 4 -> acc += a[i] * b[i];
                    default -> acc += a[i] == 0 ? b[i] : c[i];
                }
            }
            return acc;
        };
    }
}
