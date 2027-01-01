package ffi.Test.MapStringKeys1000;

import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class MapStringKeys1000FFIFfi {
    private MapStringKeys1000FFIFfi() {}

    private record Entry(String key, int val) {}

    public static Function<Object, Object> makeAction(int size) {
        final List<Entry> pa = IntStream.range(0, 500)
            .mapToObj(i -> new Entry("key_" + ((i * 37) % 500), i + 1))
            .toList();
        final List<Entry> pb = IntStream.range(0, 500)
            .mapToObj(i -> new Entry("key_" + (250 + ((i * 41) % 500)), i * 2 + 3))
            .toList();
        final List<String> qs = IntStream.range(0, 1000)
            .mapToObj(i -> "key_" + ((i * 53) % 800))
            .toList();
        return ignored -> {
            Map<String, Integer> ma = pa.stream()
                .collect(Collectors.toMap(Entry::key, Entry::val, Integer::sum));
            Map<String, Integer> mb = pb.stream()
                .collect(Collectors.toMap(Entry::key, Entry::val, Integer::sum));
            Map<String, Integer> merged = Stream.concat(ma.entrySet().stream(), mb.entrySet().stream())
                .collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue, Integer::sum));
            Map<String, Integer> filtered = merged.entrySet().stream()
                .filter(e -> e.getKey().length() >= 5 && (e.getValue() % 2) == 1)
                .collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue));
            int hitSum = qs.stream()
                .mapToInt(k -> filtered.getOrDefault(k, 0))
                .sum();
            int foldSum = filtered.entrySet().stream()
                .mapToInt(e -> e.getKey().length() + e.getValue())
                .reduce(0, (acc, x) -> (acc + x) % 1000003);
            return (hitSum + foldSum) % 1000003;
        };
    }
}
