package ffi.Test.StringSort100;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringSort100FFIFfi {
    private StringSort100FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final List<String> words = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> "word_" + ((i * 73 + 19) % 97) + "_" + i)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<String> sorted = words.subList(0, count).stream().sorted().toList();
            return IntStream.range(0, sorted.size())
                .map(idx -> {
                    String s = sorted.get(idx);
                    return (1 + (idx % 3)) * (s.length() * 17 + s.charAt(5));
                })
                .sum();
        };
    }
}
