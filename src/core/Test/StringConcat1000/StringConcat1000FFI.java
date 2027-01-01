package ffi.Test.StringConcat1000;

import java.util.Collections;
import java.util.List;
import java.util.function.Function;

public final class StringConcat1000FFIFfi {
    private StringConcat1000FFIFfi() {}

    private static int checksum(String text) {
        return text.codePoints().reduce(0, Integer::sum);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<String> input = Collections.nCopies(Math.max(0, size), "ab");
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.size());
            List<String> slice = count == input.size() ? input : input.subList(0, count);
            String combined = slice.stream().reduce("", String::concat);
            return checksum(combined);
        };
    }
}
