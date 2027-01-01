package ffi.Test.ArrayAppend1000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;
import java.util.stream.Stream;

public final class ArrayAppend1000FFIFfi {
    private ArrayAppend1000FFIFfi() {}

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Integer> left = IntStream.rangeClosed(1, n).boxed().toList();
        final List<Integer> right = IntStream.rangeClosed(n + 1, n * 2).boxed().toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), left.size());
            List<Integer> xs = count == left.size() ? left : left.subList(0, count);
            List<Integer> ys = count == right.size() ? right : right.subList(0, count);
            List<Integer> combined = Stream.concat(xs.stream(), ys.stream()).toList();
            return weightedChecksum(combined);
        };
    }
}
