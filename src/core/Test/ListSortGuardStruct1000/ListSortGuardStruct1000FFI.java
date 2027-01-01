package ffi.Test.ListSortGuardStruct1000;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class ListSortGuardStruct1000FFIFfi {
    private static final int MOD = 1_000_003;

    private ListSortGuardStruct1000FFIFfi() {}

    private record Item(int id, String name, int weight, int tag, List<Integer> deps) {}

    private sealed interface Frame permits Emit, Visit {}

    private record Emit(Item item) implements Frame {}

    private record Visit(int key) implements Frame {}

    private static List<Item> buildItems(int size) {
        int n = Math.max(0, size);
        return IntStream.range(0, n)
            .mapToObj(i -> {
                List<Integer> deps;
                if (i == 0) {
                    deps = List.of();
                } else if (i == 1) {
                    deps = List.of(0);
                } else if (i < 5) {
                    deps = List.of(i - 1, i - 2);
                } else {
                    deps = List.of(i - 1, i - 2, (i * 7) % i, (i * 13 + 1) % i);
                }
                return new Item(i, "mod_" + i, (i * 17 + 3) % 97, i % 7, deps);
            })
            .toList();
    }

    private static List<Item> topoSort(List<Item> items, int k) {
        boolean[] visited = new boolean[k];
        Deque<Frame> stack = new ArrayDeque<>(k * 2);
        for (int i = k - 1; i >= 0; i--) {
            stack.push(new Visit(i));
        }
        List<Item> sorted = new ArrayList<>(k);
        while (!stack.isEmpty()) {
            Frame top = stack.pop();
            if (top instanceof Emit emit) {
                sorted.add(emit.item());
            } else {
                int key = ((Visit) top).key();
                if (key >= 0 && key < k && !visited[key]) {
                    visited[key] = true;
                    Item it = items.get(key);
                    stack.push(new Emit(it));
                    List<Integer> deps = it.deps();
                    for (int j = deps.size() - 1; j >= 0; j--) {
                        stack.push(new Visit(deps.get(j)));
                    }
                }
            }
        }
        return List.copyOf(sorted);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Item> items = buildItems(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), items.size());
            List<Item> sorted = topoSort(items, k);
            long acc = 0;
            for (Item it : sorted) {
                acc = (acc * 31 + (long) it.id() * 7 + it.weight() + it.tag()) % MOD;
            }
            return (int) acc;
        };
    }
}
