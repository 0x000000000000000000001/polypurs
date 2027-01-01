package ffi.Test.StringFromCodePointArray1k;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringFromCodePointArray1kFFICheatcodeFfi {
    private StringFromCodePointArray1kFFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String sample = "a\uD83D\uDE00\u00E9".repeat(Math.max(0, size)) + "z";
        final int[] cps = sample.codePoints().toArray();
        return ignored -> {
            String out = new String(cps, 0, cps.length);
            int total = 0;
            for (int i = 0, len = out.length(); i < len; ) {
                int cp = out.codePointAt(i);
                total += cp;
                i += Character.charCount(cp);
            }
            return total;
        };
    }
}
