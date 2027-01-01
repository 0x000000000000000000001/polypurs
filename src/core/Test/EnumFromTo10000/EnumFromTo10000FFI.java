package ffi.Test.EnumFromTo10000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class EnumFromTo10000FFIFfi {
    private EnumFromTo10000FFIFfi() {}

    private static List<Integer> enumFromTo(int lo, int hi) {
        return hi < lo ? List.of() : IntStream.rangeClosed(lo, hi).boxed().toList();
    }

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .map(i -> (1 + (i % 2)) * values.get(i))
            .sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            return weightedChecksum(enumFromTo(1, count));
        };
    }
}
