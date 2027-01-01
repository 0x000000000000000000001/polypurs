package ffi.Test.StringToLower1k;

import java.util.Locale;
import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringToLower1kFFIFfi {
    private StringToLower1kFFIFfi() {}

    private static int checksum(String s) {
        return s.codePoints().sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        final String input = "HelloWorld_PureScript2026 ".repeat(Math.max(0, size));
        return ignored -> checksum(input.toLowerCase(Locale.ROOT));
    }
}
