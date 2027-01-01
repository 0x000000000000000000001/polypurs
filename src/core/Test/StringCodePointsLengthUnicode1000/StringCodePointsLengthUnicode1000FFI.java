package ffi.Test.StringCodePointsLengthUnicode1000;

import java.util.function.Function;

public final class StringCodePointsLengthUnicode1000FFIFfi {
    private StringCodePointsLengthUnicode1000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String unit = "a\uD83D\uDE00\u00E9";
        final String input = unit.repeat(n);
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), n);
            String text = count == n ? input : input.substring(0, count * unit.length());
            return text.codePoints().toArray().length;
        };
    }
}
