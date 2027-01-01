package ffi.Test.StringToLower1k;

import java.util.Locale;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringToLower1kFFICheatcodeFfi {
    private StringToLower1kFFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String input = "HelloWorld_PureScript2026 ".repeat(Math.max(0, size));
        return ignored -> {
            String out = input.toLowerCase(Locale.ROOT);
            int total = 0;
            for (int i = 0, n = out.length(); i < n; i++) {
                total += out.charAt(i);
            }
            return total;
        };
    }
}
