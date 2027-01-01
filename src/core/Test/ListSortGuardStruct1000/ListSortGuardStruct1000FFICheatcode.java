package ffi.Test.ListSortGuardStruct1000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class ListSortGuardStruct1000FFICheatcodeFfi {
    private static final int MOD = 1_000_003;

    private ListSortGuardStruct1000FFICheatcodeFfi() {}

    private static final class Item {
        final int id;
        final String name;
        final int weight;
        final int tag;
        final int[] deps;

        Item(int id, String name, int weight, int tag, int[] deps) {
            this.id = id;
            this.name = name;
            this.weight = weight;
            this.tag = tag;
            this.deps = deps;
        }
    }

    private static Item[] buildItems(int size) {
        int n = Math.max(0, size);
        Item[] items = new Item[n];
        for (int i = 0; i < n; i++) {
            int[] deps;
            if (i == 0) {
                deps = new int[0];
            } else if (i == 1) {
                deps = new int[] { 0 };
            } else if (i < 5) {
                deps = new int[] { i - 1, i - 2 };
            } else {
                deps = new int[] { i - 1, i - 2, (i * 7) % i, (i * 13 + 1) % i };
            }
            items[i] = new Item(i, "mod_" + i, (i * 17 + 3) % 97, i % 7, deps);
        }
        return items;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Item[] items = buildItems(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), items.length);
            if (k == 0) {
                return 0;
            }
            boolean[] visited = new boolean[k];
            int[] stk = new int[Math.max(16, k * 4)];
            int sp = 0;
            for (int i = k - 1; i >= 0; i--) {
                stk[sp++] = i;
            }
            long acc = 0;
            while (sp > 0) {
                int top = stk[--sp];
                if (top < 0) {
                    Item it = items[~top];
                    acc = (acc * 31 + (long) it.id * 7 + it.weight + it.tag) % MOD;
                } else if (top < k && !visited[top]) {
                    visited[top] = true;
                    Item it = items[top];
                    int[] deps = it.deps;
                    int need = sp + 1 + deps.length;
                    if (need > stk.length) {
                        stk = Arrays.copyOf(stk, Math.max(need, stk.length * 2));
                    }
                    stk[sp++] = ~top;
                    for (int j = deps.length - 1; j >= 0; j--) {
                        stk[sp++] = deps[j];
                    }
                }
            }
            return (int) acc;
        };
    }
}
