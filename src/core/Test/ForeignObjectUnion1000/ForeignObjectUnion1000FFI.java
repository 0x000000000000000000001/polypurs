package ffi.Test.ForeignObjectUnion1000;

import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;

public final class ForeignObjectUnion1000FFIFfi {
    private ForeignObjectUnion1000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int half = n / 2;
        final Map<String, Integer> left = Map.copyOf(IntStream.range(0, n)
            .boxed()
            .collect(Collectors.toMap(i -> "k" + i, i -> i + 1)));
        final Map<String, Integer> right = Map.copyOf(IntStream.range(0, n)
            .boxed()
            .collect(Collectors.toMap(i -> "k" + (i + half), i -> i + 10001)));
        return countObj -> {
            Map<String, Integer> merged = Stream.concat(right.entrySet().stream(), left.entrySet().stream())
                .collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue, (oldV, newV) -> newV));
            return merged.values().stream().reduce(merged.size(), Integer::sum);
        };
    }
}
