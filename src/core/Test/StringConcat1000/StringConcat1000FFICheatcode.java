package ffi.Test.StringConcat1000;

import java.util.Arrays;
import java.util.function.Function;

public final class StringConcat1000FFICheatcodeFfi {
    private StringConcat1000FFICheatcodeFfi() {}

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
        final String[] input = new String[n];
        Arrays.fill(input, "ab");
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.length);
            StringBuilder builder = new StringBuilder(count * 2);
            for (int i = 0; i < count; i++) builder.append(input[i]);
            return checksum(builder.toString());
        };
    }
}
