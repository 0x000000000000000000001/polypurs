package ffi.Test.UnfoldableUnfoldrRange10000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class UnfoldableUnfoldrRange10000FFIFfi {
    private UnfoldableUnfoldrRange10000FFIFfi() {}

    private record Step<A, B>(A value, B next) {}

    private static <A, B> List<A> unfoldr(Function<B, Step<A, B>> f, B seed) {
        List<A> out = new ArrayList<>();
        B state = seed;
        while (true) {
            Step<A, B> step = f.apply(state);
            if (step == null) {
                return List.copyOf(out);
            }
            out.add(step.value());
            state = step.next();
        }
    }

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .map(i -> (1 + (i % 2)) * values.get(i))
            .sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> arr = unfoldr(i -> i > count ? null : new Step<>(i, i + 1), 1);
            return weightedChecksum(arr);
        };
    }
}
