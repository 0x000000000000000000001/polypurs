package ffi.Test.StringCharEnumFold2000;

import java.util.function.Function;
import java.util.stream.Collectors;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringCharEnumFold2000FFIFfi {
    private StringCharEnumFold2000FFIFfi() {}

    private static int transformCode(int code) {
        if (code >= 97 && code <= 122) {
            return code - 32;
        }
        if (code >= 65 && code <= 90) {
            return code + 32;
        }
        if (code >= 224 && code <= 246) {
            return code - 32;
        }
        return code;
    }

    public static Function<Object, Object> makeAction(int reps) {
        final String big = "Hello_World_0123_\u00E9\u00E0\u00FC_PureScript_".repeat(Math.max(0, reps));
        return ignored -> {
            String rebuilt = big.chars()
                .map(StringCharEnumFold2000FFIFfi::transformCode)
                .mapToObj(c -> String.valueOf((char) c))
                .collect(Collectors.joining());
            int hash = 0;
            for (int i = 0, len = rebuilt.length(); i < len; i++) {
                hash = (hash * 31 + rebuilt.charAt(i)) % 1000003;
            }
            return (hash + rebuilt.length()) % 1000003;
        };
    }
}
