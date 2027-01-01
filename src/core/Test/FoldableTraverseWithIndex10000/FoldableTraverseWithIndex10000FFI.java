package ffi.Test.FoldableTraverseWithIndex10000;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class FoldableTraverseWithIndex10000FFIFfi {
    private FoldableTraverseWithIndex10000FFIFfi() {}

    @FunctionalInterface
    private interface IndexedFn<A, B> {
        B apply(int index, A value);
    }

    private static <A, B> Optional<List<B>> traverseWithIndex(IndexedFn<A, Optional<B>> f, List<A> xs) {
        List<B> out = new ArrayList<>(xs.size());
        for (int i = 0, n = xs.size(); i < n; i++) {
            Optional<B> v = f.apply(i, xs.get(i));
            if (v.isEmpty()) {
                return Optional.empty();
            }
            out.add(v.get());
        }
        return Optional.of(List.copyOf(out));
    }

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .map(i -> (1 + (i % 2)) * values.get(i))
            .sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> xs = count == input.size() ? input : input.subList(0, count);
            Optional<List<Integer>> res = traverseWithIndex(
                (i, x) -> x > 0 ? Optional.of(x + (i % 7)) : Optional.empty(),
                xs
            );
            return res.map(FoldableTraverseWithIndex10000FFIFfi::weightedChecksum).orElse(-1);
        };
    }
}
