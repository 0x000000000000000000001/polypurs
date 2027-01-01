package ffi.Test.FoldableFoldMapString100;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class FoldableFoldMapString100FFICheatcodeFfi {
    private FoldableFoldMapString100FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) {
            input[i] = i + 1;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            StringBuilder sb = new StringBuilder(count * 4);
            for (int i = 0; i < count; i++) {
                sb.append(input[i]).append(',');
            }
            String out = sb.toString();
            int total = 0;
            for (int i = 0, len = out.length(); i < len; i++) {
                total += out.charAt(i);
            }
            return total;
        };
    }
}
