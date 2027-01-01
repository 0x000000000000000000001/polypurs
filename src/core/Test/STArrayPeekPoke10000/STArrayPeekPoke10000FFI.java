package ffi.Test.STArrayPeekPoke10000;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class STArrayPeekPoke10000FFIFfi {
    private STArrayPeekPoke10000FFIFfi() {}

    private static Optional<Integer> peek(List<Integer> arr, int index) {
        if (index >= 0 && index < arr.size()) {
            return Optional.of(arr.get(index));
        }
        return Optional.empty();
    }

    private static void poke(List<Integer> arr, int index, int value) {
        if (index >= 0 && index < arr.size()) {
            arr.set(index, value);
        }
    }

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.size());
            List<Integer> arr = new ArrayList<>(count == input.size() ? input : input.subList(0, count));
            for (int i = 0; i < count; i++) {
                final int idx = i;
                peek(arr, idx).ifPresent(v -> poke(arr, idx, v + 1));
            }
            return weightedChecksum(arr);
        };
    }
}
