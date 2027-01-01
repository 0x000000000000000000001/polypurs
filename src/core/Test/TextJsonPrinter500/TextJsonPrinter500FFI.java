package ffi.Test.TextJsonPrinter500;

import java.util.List;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class TextJsonPrinter500FFIFfi {
    private TextJsonPrinter500FFIFfi() {}

    private sealed interface Json permits JNull, JBool, JInt, JStr, JArr, JObj {}

    private record JNull() implements Json {}
    private record JBool(boolean value) implements Json {}
    private record JInt(int value) implements Json {}
    private record JStr(String value) implements Json {}
    private record JArr(List<Json> items) implements Json {}
    private record JField(String key, Json value) {}
    private record JObj(List<JField> fields) implements Json {}

    private static final JNull J_NULL = new JNull();

    private static String escapeStr(String s) {
        StringBuilder sb = new StringBuilder(s.length() + 4);
        sb.append('"');
        s.chars().forEach(c -> {
            if (c == '"') {
                sb.append("\\\"");
            } else if (c == '\\') {
                sb.append("\\\\");
            } else if (c == '\n') {
                sb.append("\\n");
            } else {
                sb.append((char) c);
            }
        });
        sb.append('"');
        return sb.toString();
    }

    private static String printJson(Json j) {
        if (j instanceof JNull) {
            return "null";
        }
        if (j instanceof JBool b) {
            return b.value() ? "true" : "false";
        }
        if (j instanceof JInt n) {
            return Integer.toString(n.value());
        }
        if (j instanceof JStr s) {
            return escapeStr(s.value());
        }
        if (j instanceof JArr arr) {
            return "[" + arr.items().stream()
                .map(TextJsonPrinter500FFIFfi::printJson)
                .collect(Collectors.joining(",")) + "]";
        }
        JObj obj = (JObj) j;
        return "{" + obj.fields().stream()
            .map(f -> escapeStr(f.key()) + ":" + printJson(f.value()))
            .collect(Collectors.joining(",")) + "}";
    }

    private static Json mkItem(int i) {
        String suffix = (i % 7 == 0) ? "\\\"ok" : "";
        return new JObj(List.of(
            new JField("id", new JInt(i)),
            new JField("name", new JStr("item_" + i + suffix)),
            new JField("active", new JBool(i % 2 == 0)),
            new JField("tags", new JArr(List.of(
                new JInt(Math.floorMod(i, 5)),
                new JInt(Math.floorMod(i * 3, 11)),
                (i % 4 == 0) ? J_NULL : new JStr("std")
            )))
        ));
    }

    private static long hashStr(String s) {
        long acc = 0L;
        for (int i = 0, len = s.length(); i < len; i++) {
            acc = (acc * 31L + s.charAt(i)) % 1_000_003L;
        }
        return acc;
    }

    private static int run(List<Json> items) {
        Json doc = new JArr(items);
        String out = printJson(doc);
        return (int) (((long) out.length() * 17L + hashStr(out)) % 1_000_003L);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Json> items = IntStream.range(0, n)
            .mapToObj(TextJsonPrinter500FFIFfi::mkItem)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), items.size());
            List<Json> slice = (k == items.size()) ? items : items.subList(0, k);
            return run(slice);
        };
    }
}
