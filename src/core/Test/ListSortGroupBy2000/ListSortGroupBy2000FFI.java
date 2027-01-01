package ffi.Test.ListSortGroupBy2000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class ListSortGroupBy2000FFIFfi {
    private ListSortGroupBy2000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> ((i + 1) * 73 + 19) % 199)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> sorted = input.subList(0, count).stream().sorted().toList();
            List<List<Integer>> groups = new ArrayList<>();
            for (int v : sorted) {
                int n = groups.size();
                if (n > 0 && groups.get(n - 1).get(0) == v) {
                    groups.get(n - 1).add(v);
                } else {
                    List<Integer> g = new ArrayList<>();
                    g.add(v);
                    groups.add(g);
                }
            }
            int acc = 0;
            for (List<Integer> g : groups) {
                acc = (acc * 31 + g.get(0) * g.size()) % 1000003;
            }
            return acc;
        };
    }
}
