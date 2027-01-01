package ffi.Test.StringCharEnumFold2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringCharEnumFold2000FFICheatcodeFfi {
    private StringCharEnumFold2000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int reps) {
        final String big = "Hello_World_0123_\u00E9\u00E0\u00FC_PureScript_".repeat(Math.max(0, reps));
        return ignored -> {
            int n = big.length();
            int hash = 0;
            for (int i = 0; i < n; i++) {
                int c = big.charAt(i);
                if (c >= 97 && c <= 122) {
                    c -= 32;
                } else if (c >= 65 && c <= 90) {
                    c += 32;
                } else if (c >= 224 && c <= 246) {
                    c -= 32;
                }
                hash = (hash * 31 + c) % 1000003;
            }
            return (hash + n) % 1000003;
        };
    }
}
