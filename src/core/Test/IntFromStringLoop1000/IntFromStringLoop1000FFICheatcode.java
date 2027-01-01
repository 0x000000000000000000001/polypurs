package ffi.Test.IntFromStringLoop1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class IntFromStringLoop1000FFICheatcodeFfi {
    private IntFromStringLoop1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String[] samples = new String[n];
        for (int i = 0; i < n; i++) {
            int r = i & 3;
            if (r == 0) {
                samples[i] = Integer.toString(i * 13 + 7);
            } else if (r == 1) {
                samples[i] = Integer.toString(-(i * 7 + 3));
            } else if (r == 2) {
                samples[i] = "notanint" + i;
            } else {
                samples[i] = Integer.toString(i * 5 + 11);
            }
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 0; i < count; i++) {
                String s = samples[i];
                int len = s.length();
                if (len == 0) {
                    acc -= 1;
                    continue;
                }
                int j = 0;
                boolean neg = false;
                if (s.charAt(0) == '-') {
                    neg = true;
                    j = 1;
                }
                boolean ok = j < len;
                long val = 0;
                for (; j < len; j++) {
                    int d = s.charAt(j) - '0';
                    if (d < 0 || d > 9) {
                        ok = false;
                        break;
                    }
                    val = val * 10L + d;
                    if (val > 2147483648L) {
                        ok = false;
                        break;
                    }
                }
                if (ok) {
                    long signed = neg ? -val : val;
                    if (signed >= Integer.MIN_VALUE && signed <= Integer.MAX_VALUE) {
                        acc += (int) signed;
                    } else {
                        acc -= 1;
                    }
                } else {
                    acc -= 1;
                }
            }
            return acc;
        };
    }
}
