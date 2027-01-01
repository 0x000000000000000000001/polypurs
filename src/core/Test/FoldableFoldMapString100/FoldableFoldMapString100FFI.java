package ffi.Test.FoldableFoldMapString100;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class FoldableFoldMapString100FFIFfi {
    private FoldableFoldMapString100FFIFfi() {}

    private static <A> String foldMap(Function<A, String> f, List<A> xs) {
        return xs.stream().map(f).reduce("", String::concat);
    }

    private static int checksum(String s) {
        return s.codePoints().sum();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> xs = count == input.size() ? input : input.subList(0, count);
            return checksum(foldMap(x -> x + ",", xs));
        };
    }
}
