package ffi.Test.StringSplit1000;

import java.util.Arrays;
import java.util.List;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.Stream;

public final class StringSplit1000FFIFfi {
    private StringSplit1000FFIFfi() {}

    private static int checksum(String text) {
        return text.codePoints().reduce(0, Integer::sum);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String input = Stream.generate(() -> "abc").limit(n).collect(Collectors.joining(","));
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), n);
            String text = count == n ? input : (count == 0 ? "" : input.substring(0, count * 4 - 1));
            List<String> parts = Arrays.asList(text.split(",", -1));
            return parts.stream().reduce(parts.size(), (total, part) -> total + checksum(part), Integer::sum);
        };
    }
}
