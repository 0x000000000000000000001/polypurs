package ffi.Test.ForeignObjectLookupLoop1000;

import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

public final class ForeignObjectLookupLoop1000FFIFfi {
    private ForeignObjectLookupLoop1000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final Map<String, Integer> obj = Map.copyOf(IntStream.range(0, n)
            .boxed()
            .collect(Collectors.toMap(i -> "k" + i, i -> i + 1)));
        final List<String> queries = IntStream.range(0, n)
            .mapToObj(i -> (i % 2 == 0 ? "k" : "m") + i)
            .toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), queries.size());
            List<String> slice = count == queries.size() ? queries : queries.subList(0, count);
            return slice.stream().reduce(
                0,
                (acc, key) -> acc + Optional.ofNullable(obj.get(key)).orElse(0),
                Integer::sum);
        };
    }
}
