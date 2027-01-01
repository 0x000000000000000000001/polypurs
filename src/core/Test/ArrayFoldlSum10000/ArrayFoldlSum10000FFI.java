package ffi.Test.ArrayFoldlSum10000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class ArrayFoldlSum10000FFIFfi {
    private ArrayFoldlSum10000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.size());
            List<Integer> slice = count == input.size() ? input : input.subList(0, count);
            return slice.stream().reduce(0, Integer::sum);
        };
    }
}
