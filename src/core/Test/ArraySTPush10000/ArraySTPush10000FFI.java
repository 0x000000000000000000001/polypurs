package ffi.Test.ArraySTPush10000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class ArraySTPush10000FFIFfi {
    private ArraySTPush10000FFIFfi() {}

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            List<Integer> arr = new ArrayList<>();
            Consumer<Integer> push = arr::add;
            for (int i = 1; i <= count; i++) {
                push.accept(i);
            }
            return weightedChecksum(arr);
        };
    }
}
