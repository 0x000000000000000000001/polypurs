package ffi.Test.StringShowEscapes1k;

import java.util.function.Function;
import java.util.stream.Collectors;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringShowEscapes1kFFIFfi {
    private StringShowEscapes1kFFIFfi() {}

    private static String escapeChar(int c) {
        return switch (c) {
            case '\\' -> "\\\\";
            case '"' -> "\\\"";
            case '\n' -> "\\n";
            case '\r' -> "\\r";
            case '\t' -> "\\t";
            default -> Character.toString(c);
        };
    }

    private static String showString(String s) {
        return s.codePoints()
            .mapToObj(StringShowEscapes1kFFIFfi::escapeChar)
            .collect(Collectors.joining("", "\"", "\""));
    }

    private static int checksum(String s) {
        return s.codePoints().sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        final String input = "line\"a\\b\tc\n123456789".repeat(Math.max(0, size));
        return ignored -> checksum(showString(input));
    }
}
