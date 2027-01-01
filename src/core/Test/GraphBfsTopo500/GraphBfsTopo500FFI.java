package ffi.Test.GraphBfsTopo500;

import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

// FP-style native Java implementation (two-list functional queue); graph prepared once in makeAction.
public final class GraphBfsTopo500FFIFfi {
    private GraphBfsTopo500FFIFfi() {}

    private record Item(int node, int depth) {}
    private record Cons(Item head, Cons tail) {}
    private record Queue(Cons front, Cons back) {}
    private record Popped(Item item, Queue rest) {}

    private static Queue push(Item x, Queue q) {
        return new Queue(q.front(), new Cons(x, q.back()));
    }

    private static Cons reverse(Cons xs) {
        Cons r = null;
        while (xs != null) {
            r = new Cons(xs.head(), r);
            xs = xs.tail();
        }
        return r;
    }

    private static Popped pop(Queue q) {
        if (q.front() != null) {
            return new Popped(q.front().head(), new Queue(q.front().tail(), q.back()));
        }
        Cons rev = reverse(q.back());
        if (rev == null) {
            return null;
        }
        return new Popped(rev.head(), new Queue(rev.tail(), null));
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(1, size);
        final Map<Integer, List<Integer>> graph = IntStream.range(0, n)
            .boxed()
            .collect(Collectors.toUnmodifiableMap(
                u -> u,
                u -> List.of((u * 3 + 1) % n, (u * 7 + 5) % n, (u + 13) % n)
            ));
        return ignored -> {
            Set<Integer> visited = new HashSet<>();
            visited.add(0);
            Queue q = push(new Item(0, 0), new Queue(null, null));
            int acc = 0;
            Popped p;
            while ((p = pop(q)) != null) {
                Item cur = p.item();
                q = p.rest();
                for (int next : graph.getOrDefault(cur.node(), List.of())) {
                    if (visited.add(next)) {
                        q = push(new Item(next, cur.depth() + 1), q);
                    }
                }
                acc = (acc + cur.node() * 17 + cur.depth() * 31) % 1000003;
            }
            return acc;
        };
    }
}
