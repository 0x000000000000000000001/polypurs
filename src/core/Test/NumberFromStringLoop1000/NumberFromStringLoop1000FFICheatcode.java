package ffi.Test.NumberFromStringLoop1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class NumberFromStringLoop1000FFICheatcodeFfi {
    private NumberFromStringLoop1000FFICheatcodeFfi() {}

    private static boolean isDecimalFloatSyntax(String s) {
        int len = s.length();
        int i = 0;
        while (i < len && s.charAt(i) <= ' ') {
            i++;
        }
        int end = len;
        while (end > i && s.charAt(end - 1) <= ' ') {
            end--;
        }
        if (i >= end) {
            return false;
        }
        char c = s.charAt(i);
        if (c == '+' || c == '-') {
            i++;
        }
        int intDigits = 0;
        while (i < end) {
            char ch = s.charAt(i);
            if (ch >= '0' && ch <= '9') {
                intDigits++;
                i++;
            } else {
                break;
            }
        }
        int fracDigits = 0;
        if (i < end && s.charAt(i) == '.') {
            i++;
            while (i < end) {
                char ch = s.charAt(i);
                if (ch >= '0' && ch <= '9') {
                    fracDigits++;
                    i++;
                } else {
                    break;
                }
            }
        }
        if (intDigits == 0 && fracDigits == 0) {
            return false;
        }
        if (i < end && (s.charAt(i) == 'e' || s.charAt(i) == 'E')) {
            i++;
            if (i < end && (s.charAt(i) == '+' || s.charAt(i) == '-')) {
                i++;
            }
            int expDigits = 0;
            while (i < end) {
                char ch = s.charAt(i);
                if (ch >= '0' && ch <= '9') {
                    expDigits++;
                    i++;
                } else {
                    break;
                }
            }
            if (expDigits == 0) {
                return false;
            }
        }
        return i == end;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String[] samples = new String[n];
        for (int i = 0; i < n; i++) {
            int r = i & 3;
            if (r == 0) {
                samples[i] = (i % 97) + ".25";
            } else if (r == 1) {
                samples[i] = "-" + ((i % 53) + 1) + ".5";
            } else if (r == 2) {
                samples[i] = ((i % 9) + 1) + ".5e2";
            } else {
                samples[i] = "badnum" + i;
            }
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            double total = 0.0;
            for (int i = 0; i < count; i++) {
                String s = samples[i];
                if (isDecimalFloatSyntax(s)) {
                    double v = Double.parseDouble(s);
                    total += Double.isFinite(v) ? v : -1.0;
                } else {
                    total -= 1.0;
                }
            }
            return (int) Math.floor(total * 100.0);
        };
    }
}
