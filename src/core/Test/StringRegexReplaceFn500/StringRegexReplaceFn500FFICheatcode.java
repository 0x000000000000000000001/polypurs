package ffi.Test.StringRegexReplaceFn500;

import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class StringRegexReplaceFn500FFICheatcodeFfi {
    private StringRegexReplaceFn500FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String[] inputs = new String[n];
        for (int i = 0; i < n; i++) {
            inputs[i] = "user_" + i + " sent msg_" + ((i * 17) % 99) + " with code_" + ((i * 31) % 500);
        }
        final Pattern rx = Pattern.compile("([a-z]+)_([0-9]+)");
        return arg -> {
            int count = ((Integer) arg).intValue();
            Matcher matcher = rx.matcher("");
            StringBuilder sb = new StringBuilder(64);
            int acc = 0;
            for (int i = 0; i < count; i++) {
                String s = inputs[i];
                sb.setLength(0);
                matcher.reset(s);
                int last = 0;
                while (matcher.find()) {
                    sb.append(s, last, matcher.start());
                    sb.append('[');
                    sb.append(s, matcher.start(1), matcher.end(1));
                    sb.append(':');
                    sb.append(s, matcher.start(2), matcher.end(2));
                    sb.append(']');
                    last = matcher.end();
                }
                sb.append(s, last, s.length());
                acc = (acc + sb.length()) % 1000003;
            }
            return acc;
        };
    }
}
