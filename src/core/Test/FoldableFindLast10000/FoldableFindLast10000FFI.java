package ffi.Test.FoldableFindLast10000;

import java.util.List;
import java.util.Optional;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class FoldableFindLast10000FFIFfi {
    private FoldableFindLast10000FFIFfi() {}

    private static <A> Optional<A> find(Predicate<A> pred, List<A> xs) {
        return xs.stream().filter(pred).findFirst();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> xs = count == input.size() ? input : input.subList(0, count);
            int a = find(x -> x == 9999, xs).orElse(0);
            int b = find(x -> x == -1, xs).orElse(-1);
            return a + b;
        };
    }
}
