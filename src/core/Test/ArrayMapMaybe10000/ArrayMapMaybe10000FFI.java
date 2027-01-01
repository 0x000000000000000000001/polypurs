package ffi.Test.ArrayMapMaybe10000;

import java.util.List;
import java.util.Optional;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class ArrayMapMaybe10000FFIFfi {
    private ArrayMapMaybe10000FFIFfi() {}

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.size());
            List<Integer> slice = count == input.size() ? input : input.subList(0, count);
            List<Integer> mapped = slice.stream()
                .map(x -> x % 3 == 0 ? Optional.<Integer>empty() : Optional.of(x * 2 + 1))
                .flatMap(Optional::stream)
                .toList();
            return weightedChecksum(mapped);
        };
    }
}
