package ffi.Test.ArrayEqNeqLast10000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class ArrayEqNeqLast10000FFIFfi {
    private ArrayEqNeqLast10000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Integer> left = IntStream.rangeClosed(1, n).boxed().toList();
        final List<Integer> right = IntStream.range(0, n)
            .map(i -> i == n - 1 ? n + 1 : i + 1)
            .boxed()
            .toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), left.size());
            boolean equal = IntStream.range(0, count).allMatch(i -> left.get(i).equals(right.get(i)));
            return equal ? 1 : 0;
        };
    }
}
