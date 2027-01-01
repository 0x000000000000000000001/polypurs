package ffi.Test.NumberShowLoop1000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumberShowLoop1000FFIFfi {
    private NumberShowLoop1000FFIFfi() {}

    private static double mkNum(int i) {
        return switch (i % 4) {
            case 0 -> (i % 97) + 0.25;
            case 1 -> -((i % 53) + 1 + 0.5);
            case 2 -> (i % 89) + 1;
            default -> (i % 41) + 0.75;
        };
    }

    private static String showNum(double x) {
        String s = Double.toString(x);
        if (s.indexOf('.') == -1 && s.indexOf('e') == -1 && s.indexOf('E') == -1) {
            return s + ".0";
        }
        return s;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Double> nums = IntStream.range(0, Math.max(0, size))
            .mapToObj(NumberShowLoop1000FFIFfi::mkNum)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Double> xs = count == nums.size() ? nums : nums.subList(0, count);
            return xs.stream()
                .mapToInt(x -> showNum(x).length())
                .sum();
        };
    }
}
