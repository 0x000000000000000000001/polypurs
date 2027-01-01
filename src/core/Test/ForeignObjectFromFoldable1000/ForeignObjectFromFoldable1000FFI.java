package ffi.Test.ForeignObjectFromFoldable1000;

import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

public final class ForeignObjectFromFoldable1000FFIFfi {
    private ForeignObjectFromFoldable1000FFIFfi() {}

    private record Entry(String key, int value) {}

    public static Function<Object, Object> makeAction(int size) {
        final List<Entry> pairs = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> new Entry("k" + i, i + 1))
            .toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), pairs.size());
            List<Entry> slice = count == pairs.size() ? pairs : pairs.subList(0, count);
            Map<String, Integer> obj = slice.stream()
                .collect(Collectors.toMap(Entry::key, Entry::value, (oldV, newV) -> newV));
            return obj.values().stream().reduce(obj.size(), Integer::sum);
        };
    }
}
