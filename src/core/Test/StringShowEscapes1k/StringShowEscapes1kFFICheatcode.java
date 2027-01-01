package ffi.Test.StringShowEscapes1k;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringShowEscapes1kFFICheatcodeFfi {
    private StringShowEscapes1kFFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String input = "line\"a\\b\tc\n123456789".repeat(Math.max(0, size));
        return ignored -> {
            int n = input.length();
            StringBuilder sb = new StringBuilder(n + (n >>> 2) + 2);
            sb.append('"');
            for (int i = 0; i < n; i++) {
                char c = input.charAt(i);
                switch (c) {
                    case '\\' -> sb.append("\\\\");
                    case '"' -> sb.append("\\\"");
                    case '\n' -> sb.append("\\n");
                    case '\r' -> sb.append("\\r");
                    case '\t' -> sb.append("\\t");
                    default -> sb.append(c);
                }
            }
            sb.append('"');
            String out = sb.toString();
            int total = 0;
            for (int i = 0, m = out.length(); i < m; i++) {
                total += out.charAt(i);
            }
            return total;
        };
    }
}
