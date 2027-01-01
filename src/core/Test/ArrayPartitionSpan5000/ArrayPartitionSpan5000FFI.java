package ffi.Test.ArrayPartitionSpan5000;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.function.Function;
import java.util.function.IntPredicate;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class ArrayPartitionSpan5000FFIFfi {
    private ArrayPartitionSpan5000FFIFfi() {}

    private record Partition(List<Integer> yes, List<Integer> no) {}
    private record Span(List<Integer> init, List<Integer> rest) {}

    private static Partition partition(IntPredicate pred, List<Integer> xs) {
        List<Integer> yes = new ArrayList<>();
        List<Integer> no = new ArrayList<>();
        for (int x : xs) {
            if (pred.test(x)) {
                yes.add(x);
            } else {
                no.add(x);
            }
        }
        return new Partition(List.copyOf(yes), List.copyOf(no));
    }

    private static Span span(IntPredicate pred, List<Integer> xs) {
        int split = 0;
        int n = xs.size();
        while (split < n && pred.test(xs.get(split))) {
            split++;
        }
        return new Span(List.copyOf(xs.subList(0, split)), List.copyOf(xs.subList(split, n)));
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> (i * 41 + 7) % 5000)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> arr = count == input.size() ? input : input.subList(0, count);
            Partition part = partition(x -> (x % 3) == 0, arr);
            List<Integer> indexed = IntStream.range(0, part.yes().size())
                .mapToObj(i -> (part.yes().get(i) + i * 2) % 1000003)
                .toList();
            Span sp = span(x -> x < 4500, part.no());
            List<Integer> rev = new ArrayList<>(sp.init());
            Collections.reverse(rev);
            int s1 = indexed.stream().reduce(0, (a, b) -> (a + b) % 1000003);
            int s2 = rev.stream().reduce(0, (a, b) -> (a + b) % 1000003);
            return (s1 + s2 + sp.rest().size()) % 1000003;
        };
    }
}
