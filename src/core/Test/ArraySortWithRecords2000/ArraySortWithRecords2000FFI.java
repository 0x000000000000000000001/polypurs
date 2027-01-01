package ffi.Test.ArraySortWithRecords2000;

import java.util.Comparator;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable record fixtures are prepared once in makeAction.
public final class ArraySortWithRecords2000FFIFfi {
    private ArraySortWithRecords2000FFIFfi() {}

    private record Item(int id, int score, String tag) {}

    public static Function<Object, Object> makeAction(int size) {
        final List<Item> items = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> new Item(i, (i * 97 + 31) % 503, "item_" + (i % 17)))
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Item> sorted = items.subList(0, count).stream()
                .sorted(Comparator.comparingInt(Item::score))
                .toList();
            int acc = 0;
            for (int i = 0, n = sorted.size(); i < n; i++) {
                Item r = sorted.get(i);
                acc = (acc + (i + 1) * (r.score() + 1) + r.id()) % 1000003;
            }
            return acc;
        };
    }
}
