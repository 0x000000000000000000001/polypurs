package ffi.Test.StringTakeCodePointsUnicode1500;

import java.util.function.Function;

public final class StringTakeCodePointsUnicode1500FFIFfi {
    private StringTakeCodePointsUnicode1500FFIFfi() {}

    private static int checksum(String text) {
        return text.codePoints().reduce(0, Integer::sum);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String input = "a\uD83D\uDE00\u00E9".repeat(n);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            int take = count + (count / 2);
            String taken = input.codePoints()
                .limit(take)
                .collect(StringBuilder::new, StringBuilder::appendCodePoint, StringBuilder::append)
                .toString();
            return checksum(taken);
        };
    }
}
