package ffi.Test.StringRegexTokenize1k;

import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringRegexTokenize1kFFIFfi {
    private StringRegexTokenize1kFFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String input = "let value42 = (alpha + beta9) * 123 - gamma\n".repeat(Math.max(0, size));
        final Pattern pattern = Pattern.compile("^([a-zA-Z_][a-zA-Z0-9_]*|[0-9]+|[+*/=()-]+|[ \\t\\n]+)");
        return ignored -> {
            String rem = input;
            int idx = 0;
            int acc = 0;
            while (!rem.isEmpty()) {
                Matcher matcher = pattern.matcher(rem);
                if (!matcher.lookingAt()) {
                    break;
                }
                String tok = matcher.group(0);
                int len = tok.length();
                if (len == 0) {
                    break;
                }
                acc += len * (1 + (idx % 3));
                rem = rem.substring(len);
                idx++;
            }
            return acc;
        };
    }
}
