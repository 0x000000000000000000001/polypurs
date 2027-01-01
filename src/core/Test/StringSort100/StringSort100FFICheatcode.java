package ffi.Test.StringSort100;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringSort100FFICheatcodeFfi {
    private StringSort100FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String[] words = new String[n];
        for (int i = 0; i < n; i++) {
            words[i] = "word_" + ((i * 73 + 19) % 97) + "_" + i;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            String[] copy = Arrays.copyOf(words, count);
            Arrays.sort(copy);
            int acc = 0;
            for (int idx = 0; idx < count; idx++) {
                String s = copy[idx];
                acc += (1 + (idx % 3)) * (s.length() * 17 + s.charAt(5));
            }
            return acc;
        };
    }
}
