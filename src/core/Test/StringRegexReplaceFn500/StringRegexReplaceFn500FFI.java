package ffi.Test.StringRegexReplaceFn500;

import java.util.List;
import java.util.function.Function;
import java.util.regex.Pattern;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class StringRegexReplaceFn500FFIFfi {
    private StringRegexReplaceFn500FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final List<String> inputs = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> "user_" + i + " sent msg_" + ((i * 17) % 99) + " with code_" + ((i * 31) % 500))
            .toList();
        final Pattern rx = Pattern.compile("([a-z]+)_([0-9]+)");
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<String> slice = count == inputs.size() ? inputs : inputs.subList(0, count);
            int acc = 0;
            for (String s : slice) {
                String out = rx.matcher(s).replaceAll(mr -> "[" + mr.group(1) + ":" + mr.group(2) + "]");
                acc = (acc + out.length()) % 1000003;
            }
            return acc;
        };
    }
}
