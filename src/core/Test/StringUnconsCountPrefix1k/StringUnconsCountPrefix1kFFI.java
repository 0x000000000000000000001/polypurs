package ffi.Test.StringUnconsCountPrefix1k;

import java.util.function.Function;
import java.util.function.IntPredicate;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringUnconsCountPrefix1kFFIFfi {
    private StringUnconsCountPrefix1kFFIFfi() {}

    private record Uncons(char head, String tail) {}

    private static boolean isIdentChar(int code) {
        return (code >= 97 && code <= 122)
            || (code >= 65 && code <= 90)
            || (code >= 48 && code <= 57)
            || code == 95;
    }

    private static Uncons uncons(String s) {
        return s.isEmpty() ? null : new Uncons(s.charAt(0), s.substring(1));
    }

    private static int countPrefix(IntPredicate pred, String s) {
        int i = 0;
        int len = s.length();
        while (i < len && pred.test(s.charAt(i))) {
            i++;
        }
        return i;
    }

    public static Function<Object, Object> makeAction(int size) {
        final String input = "alpha123 + beta_45 = gamma9; ".repeat(Math.max(0, size));
        final IntPredicate identPred = StringUnconsCountPrefix1kFFIFfi::isIdentChar;
        return ignored -> {
            String rem = input;
            int idx = 0;
            int acc = 0;
            Uncons step;
            while ((step = uncons(rem)) != null) {
                char head = step.head();
                String tail = step.tail();
                if (identPred.test(head)) {
                    int restLen = countPrefix(identPred, tail);
                    acc += (1 + restLen) * (1 + (idx % 3)) + head;
                    rem = tail.substring(restLen);
                } else {
                    acc += head;
                    rem = tail;
                }
                idx++;
            }
            return acc;
        };
    }
}
