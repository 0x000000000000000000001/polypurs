package ffi.Test.StringFromCodePointArray1k;

import java.util.List;
import java.util.function.Function;
import java.util.stream.Collectors;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringFromCodePointArray1kFFIFfi {
    private StringFromCodePointArray1kFFIFfi() {}

    private static String fromCodePoints(List<Integer> cps) {
        return cps.stream()
            .map(Character::toString)
            .collect(Collectors.joining());
    }

    private static int checksum(String s) {
        return s.codePoints().sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        final String sample = "a\uD83D\uDE00\u00E9".repeat(Math.max(0, size)) + "z";
        final List<Integer> cps = sample.codePoints().boxed().toList();
        return ignored -> checksum(fromCodePoints(cps));
    }
}
