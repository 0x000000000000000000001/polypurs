package ffi.Test.ForeignObjectMapFilter1000;

import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

public final class ForeignObjectMapFilter1000FFIFfi {
    private ForeignObjectMapFilter1000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final Map<String, Integer> obj = Map.copyOf(IntStream.range(0, n)
            .boxed()
            .collect(Collectors.toMap(i -> "k" + i, i -> i + 1)));
        return countObj -> {
            Map<String, Integer> mapped = obj.entrySet().stream()
                .collect(Collectors.toMap(Map.Entry::getKey, e -> e.getValue() * 3 + 1));
            Map<String, Integer> filtered = mapped.entrySet().stream()
                .filter(e -> e.getValue() % 2 == 0)
                .collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue));
            return filtered.values().stream().reduce(filtered.size(), Integer::sum);
        };
    }
}
