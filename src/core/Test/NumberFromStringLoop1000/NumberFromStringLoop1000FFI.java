package ffi.Test.NumberFromStringLoop1000;

import java.util.List;
import java.util.OptionalDouble;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumberFromStringLoop1000FFIFfi {
    private NumberFromStringLoop1000FFIFfi() {}

    private static String mkSample(int i) {
        return switch (i % 4) {
            case 0 -> (i % 97) + ".25";
            case 1 -> "-" + ((i % 53) + 1) + ".5";
            case 2 -> ((i % 9) + 1) + ".5e2";
            default -> "badnum" + i;
        };
    }

    private static OptionalDouble parseFiniteDouble(String s) {
        if (s.isBlank()) {
            return OptionalDouble.empty();
        }
        try {
            double v = Double.parseDouble(s);
            return Double.isFinite(v) ? OptionalDouble.of(v) : OptionalDouble.empty();
        } catch (NumberFormatException e) {
            return OptionalDouble.empty();
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<String> samples = IntStream.range(0, Math.max(0, size))
            .mapToObj(NumberFromStringLoop1000FFIFfi::mkSample)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<String> xs = count == samples.size() ? samples : samples.subList(0, count);
            double total = xs.stream()
                .mapToDouble(s -> parseFiniteDouble(s).orElse(-1.0))
                .reduce(0.0, Double::sum);
            return (int) Math.floor(total * 100.0);
        };
    }
}
