package ffi.Test.StringReplaceAll1k;

import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringReplaceAll1kFFIFfi {
    private StringReplaceAll1kFFIFfi() {}

    private static int checksum(String s) {
        return s.codePoints().sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        final String input = "abc_foo_12".repeat(Math.max(0, size));
        return ignored -> checksum(input.replace("foo", "barbaz"));
    }
}
