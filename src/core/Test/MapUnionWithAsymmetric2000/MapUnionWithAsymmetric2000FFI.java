package ffi.Test.MapUnionWithAsymmetric2000;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class MapUnionWithAsymmetric2000FFIFfi {
    private static final int MOD = 1_000_000_007;

    private record Entry(String key, int value) {}

    private static List<Entry> makeDelta(int i) {
        String k1 = "sym_" + ((i * 11 + 3) % 503);
        int v1 = (i % 17) + 1;
        String k2 = "sym_" + ((i * 7 + 1) % 503);
        int v2 = (i % 13) + 1;
        return k1.equals(k2)
            ? List.of(new Entry(k2, v2))
            : List.of(new Entry(k1, v1), new Entry(k2, v2));
    }

    private static Map<String, Integer> mergeDelta(Map<String, Integer> acc, List<Entry> delta) {
        for (Entry e : delta) {
            acc.merge(e.key(), e.value(), Integer::sum);
        }
        return acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        int n = Math.max(0, size);
        List<List<Entry>> deltas = IntStream.range(0, n)
            .mapToObj(MapUnionWithAsymmetric2000FFIFfi::makeDelta)
            .toList();
        return countObj -> {
            int count = Math.min(Math.max(0, (Integer) countObj), deltas.size());
            Map<String, Integer> merged = new HashMap<>(512);
            deltas.subList(0, count).forEach(delta -> mergeDelta(merged, delta));
            int total = merged.values().stream()
                .reduce(0, (acc, v) -> (acc + v) % MOD);
            return total + merged.size();
        };
    }
}
