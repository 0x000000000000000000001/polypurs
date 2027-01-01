package ffi.Test.ArraySortWithRecords2000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class ArraySortWithRecords2000FFICheatcodeFfi {
    private ArraySortWithRecords2000FFICheatcodeFfi() {}

    private static final class Item {
        final int id;
        final int score;
        final String tag;

        Item(int id, int score, String tag) {
            this.id = id;
            this.score = score;
            this.tag = tag;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final Item[] items = new Item[n];
        for (int i = 0; i < n; i++) {
            items[i] = new Item(i, (i * 97 + 31) % 503, "item_" + (i % 17));
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            Item[] out = Arrays.copyOf(items, count);
            Arrays.sort(out, (a, b) -> Integer.compare(a.score, b.score));
            int acc = 0;
            for (int i = 0; i < count; i++) {
                Item r = out[i];
                acc = (acc + (i + 1) * (r.score + 1) + r.id) % 1000003;
            }
            return acc;
        };
    }
}
