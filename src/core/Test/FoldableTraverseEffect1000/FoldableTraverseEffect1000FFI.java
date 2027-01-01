package ffi.Test.FoldableTraverseEffect1000;

import java.util.List;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class FoldableTraverseEffect1000FFIFfi {
    private FoldableTraverseEffect1000FFIFfi() {}

    private static final class IntRef {
        int value;
    }

    private static <A, B> List<B> traverse(Function<A, Supplier<B>> f, List<A> xs) {
        return xs.stream().map(x -> f.apply(x).get()).toList();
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
            IntRef ref = new IntRef();
            List<Integer> prefix = traverse(x -> () -> {
                ref.value += x;
                return ref.value;
            }, xs);
            return weightedChecksum(prefix);
        };
    }
}
