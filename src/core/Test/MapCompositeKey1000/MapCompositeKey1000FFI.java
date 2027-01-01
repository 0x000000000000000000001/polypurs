package ffi.Test.MapCompositeKey1000;

import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class MapCompositeKey1000FFIFfi {
    private MapCompositeKey1000FFIFfi() {}

    private record Key(int a, String b) {}

    public static Function<Object, Object> makeAction(int size) {
        final List<Key> keys = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> new Key((i * 19) % 97, "tag_" + (i % 29)))
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Key> ks = count == keys.size() ? keys : keys.subList(0, count);
            Map<Key, Integer> m1 = ks.stream()
                .collect(Collectors.toMap(k -> k, k -> 1, Integer::sum));
            int delN = Math.min(200, count);
            Map<Key, Integer> m2 = m1.entrySet().stream()
                .collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue));
            for (int i = 0; i < delN; i++) {
                Key k = ks.get(i);
                Integer v = m2.get(k);
                if (v != null && (v % 3) == 0) {
                    m2.remove(k);
                }
            }
            int hitSum = ks.stream()
                .mapToInt(k -> m2.getOrDefault(k, 0))
                .sum();
            int foldSum = m2.entrySet().stream()
                .mapToInt(e -> e.getKey().a() * 7 + e.getValue())
                .reduce(0, (acc, x) -> (acc + x) % 1000003);
            return (hitSum + foldSum) % 1000003;
        };
    }
}
