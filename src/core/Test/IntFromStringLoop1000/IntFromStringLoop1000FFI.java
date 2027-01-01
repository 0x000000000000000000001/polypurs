package ffi.Test.IntFromStringLoop1000;

import java.util.List;
import java.util.OptionalInt;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class IntFromStringLoop1000FFIFfi {
    private IntFromStringLoop1000FFIFfi() {}

    private static String mkSample(int i) {
        return switch (i % 4) {
            case 0 -> Integer.toString(i * 13 + 7);
            case 1 -> Integer.toString(-(i * 7 + 3));
            case 2 -> "notanint" + i;
            default -> Integer.toString(i * 5 + 11);
        };
    }

    private static OptionalInt parseStrictInt(String s) {
        int len = s.length();
        if (len == 0) {
            return OptionalInt.empty();
        }
        int start = s.charAt(0) == '-' ? 1 : 0;
        if (start == len) {
            return OptionalInt.empty();
        }
        for (int i = start; i < len; i++) {
            char c = s.charAt(i);
            if (c < '0' || c > '9') {
                return OptionalInt.empty();
            }
        }
        try {
            return OptionalInt.of(Integer.parseInt(s));
        } catch (NumberFormatException e) {
            return OptionalInt.empty();
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<String> samples = IntStream.range(0, Math.max(0, size))
            .mapToObj(IntFromStringLoop1000FFIFfi::mkSample)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<String> xs = count == samples.size() ? samples : samples.subList(0, count);
            return xs.stream()
                .mapToInt(s -> parseStrictInt(s).orElse(-1))
                .sum();
        };
    }
}
