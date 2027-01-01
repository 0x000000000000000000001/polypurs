package ffi.Test.ArrayConcat100x100;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class ArrayConcat100x100FFIFfi {
    private ArrayConcat100x100FFIFfi() {}

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        final int outer = Math.max(0, size);
        final int inner = 100;
        final List<List<Integer>> chunks = IntStream.range(0, outer)
            .mapToObj(i -> IntStream.rangeClosed(i * inner + 1, (i + 1) * inner).boxed().toList())
            .toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), chunks.size());
            List<List<Integer>> slice = count == chunks.size() ? chunks : chunks.subList(0, count);
            List<Integer> flat = slice.stream().flatMap(List::stream).toList();
            return weightedChecksum(flat);
        };
    }
}
