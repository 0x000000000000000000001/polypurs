package ffi.Test.StringUnconsCountPrefix1k;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringUnconsCountPrefix1kFFICheatcodeFfi {
    private StringUnconsCountPrefix1kFFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String input = "alpha123 + beta_45 = gamma9; ".repeat(Math.max(0, size));
        return ignored -> {
            int pos = 0;
            int idx = 0;
            int acc = 0;
            int n = input.length();
            while (pos < n) {
                char c = input.charAt(pos++);
                if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_') {
                    int start = pos;
                    while (pos < n) {
                        char b = input.charAt(pos);
                        if ((b >= 'a' && b <= 'z') || (b >= 'A' && b <= 'Z') || (b >= '0' && b <= '9') || b == '_') {
                            pos++;
                        } else {
                            break;
                        }
                    }
                    acc += (1 + (pos - start)) * (1 + (idx % 3)) + c;
                } else {
                    acc += c;
                }
                idx++;
            }
            return acc;
        };
    }
}
