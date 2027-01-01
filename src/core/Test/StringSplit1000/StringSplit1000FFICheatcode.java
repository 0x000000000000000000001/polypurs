package ffi.Test.StringSplit1000;

import java.util.ArrayList;
import java.util.function.Function;

public final class StringSplit1000FFICheatcodeFfi {
    private StringSplit1000FFICheatcodeFfi() {}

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
        final StringBuilder sb = new StringBuilder(Math.max(0, n * 4 - 1));
        for (int i = 0; i < n; i++) {
            if (i > 0) sb.append(',');
            sb.append("abc");
        }
        final String input = sb.toString();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), n);
            String text = count == n ? input : (count == 0 ? "" : input.substring(0, count * 4 - 1));
            ArrayList<String> parts = new ArrayList<>(Math.max(1, count));
            int start = 0;
            int comma;
            while ((comma = text.indexOf(',', start)) >= 0) {
                parts.add(text.substring(start, comma));
                start = comma + 1;
            }
            parts.add(text.substring(start));
            int total = parts.size();
            for (int i = 0; i < parts.size(); i++) {
                total += checksum(parts.get(i));
            }
            return total;
        };
    }
}
