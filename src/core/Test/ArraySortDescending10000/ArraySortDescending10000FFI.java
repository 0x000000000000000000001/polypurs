package ffi.Test.ArraySortDescending10000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class ArraySortDescending10000FFIFfi {
    private ArraySortDescending10000FFIFfi() {}

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Integer> input = IntStream.range(0, n).map(i -> n - i).boxed().toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.size());
            List<Integer> slice = count == input.size() ? input : input.subList(0, count);
            List<Integer> sorted = slice.stream().sorted(Integer::compare).toList();
            return weightedChecksum(sorted);
        };
    }
}
