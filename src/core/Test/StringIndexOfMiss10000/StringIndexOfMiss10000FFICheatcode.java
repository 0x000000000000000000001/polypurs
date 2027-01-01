package ffi.Test.StringIndexOfMiss10000;

import java.util.function.Function;

public final class StringIndexOfMiss10000FFICheatcodeFfi {
    private StringIndexOfMiss10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String input = "a".repeat(n) + "needle";
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), n);
            String text = count == n ? input : input.substring(0, count) + "needle";
            return text.indexOf("absent");
        };
    }
}
