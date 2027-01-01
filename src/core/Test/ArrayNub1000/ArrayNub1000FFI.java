package ffi.Test.ArrayNub1000;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class ArrayNub1000FFIFfi {
    private ArrayNub1000FFIFfi() {}

    private record Indexed(int idx, int val) {}

    private static List<Integer> nub(List<Integer> xs) {
        List<Indexed> sorted = IntStream.range(0, xs.size())
            .mapToObj(i -> new Indexed(i, xs.get(i)))
            .sorted(Comparator.comparingInt(Indexed::val).thenComparingInt(Indexed::idx))
            .toList();
        List<Indexed> dedup = new ArrayList<>(sorted.size());
        for (int i = 0, n = sorted.size(); i < n; i++) {
            Indexed cur = sorted.get(i);
            if (i == 0 || cur.val() != sorted.get(i - 1).val()) {
                dedup.add(cur);
            }
        }
        return dedup.stream()
            .sorted(Comparator.comparingInt(Indexed::idx))
            .map(Indexed::val)
            .toList();
    }

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .map(i -> (1 + (i % 2)) * values.get(i))
            .sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> (i * 37 + 13) % 251)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> xs = count == input.size() ? input : input.subList(0, count);
            return weightedChecksum(nub(xs));
        };
    }
}
