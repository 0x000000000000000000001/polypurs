package ffi.Test.StringRegexTokenize1k;

import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringRegexTokenize1kFFICheatcodeFfi {
    private StringRegexTokenize1kFFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String input = "let value42 = (alpha + beta9) * 123 - gamma\n".repeat(Math.max(0, size));
        final Pattern pattern = Pattern.compile("([a-zA-Z_][a-zA-Z0-9_]*|[0-9]+|[+*/=()-]+|[ \\t\\n]+)");
        return ignored -> {
            int n = input.length();
            Matcher matcher = pattern.matcher(input);
            int pos = 0;
            int idx = 0;
            int acc = 0;
            while (pos < n) {
                matcher.region(pos, n);
                if (!matcher.lookingAt()) {
                    break;
                }
                int end = matcher.end();
                int len = end - pos;
                if (len == 0) {
                    break;
                }
                acc += len * (1 + (idx % 3));
                pos = end;
                idx++;
            }
            return acc;
        };
    }
}
