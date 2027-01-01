package ffi.Test.StringTakeCodePointsUnicode1500;

import java.util.function.Function;

public final class StringTakeCodePointsUnicode1500FFICheatcodeFfi {
    private StringTakeCodePointsUnicode1500FFICheatcodeFfi() {}

    private static int checksum(String text) {
        int total = 0;
        int len = text.length();
        for (int i = 0; i < len; ) {
            int cp = text.codePointAt(i);
            total += cp;
            i += Character.charCount(cp);
        }
        return total;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String input = "a\uD83D\uDE00\u00E9".repeat(n);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            int take = count + (count / 2);
            int len = input.length();
            int offset = 0;
            int takenCount = 0;
            while (offset < len && takenCount < take) {
                int cp = input.codePointAt(offset);
                offset += Character.charCount(cp);
                takenCount++;
            }
            String taken = input.substring(0, offset);
            return checksum(taken);
        };
    }
}
