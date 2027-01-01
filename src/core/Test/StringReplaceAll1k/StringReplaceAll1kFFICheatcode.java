package ffi.Test.StringReplaceAll1k;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringReplaceAll1kFFICheatcodeFfi {
    private StringReplaceAll1kFFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String input = "abc_foo_12".repeat(Math.max(0, size));
        return ignored -> {
            String out = input.replace("foo", "barbaz");
            int total = 0;
            for (int i = 0, n = out.length(); i < n; i++) {
                total += out.charAt(i);
            }
            return total;
        };
    }
}
