package ffi.Test.RecordMergeShow1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class RecordMergeShow1000FFICheatcodeFfi {
    private RecordMergeShow1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int la = 1;
        final String lb = "hello";
        final boolean lc = true;
        final int rd = 42;
        final String re = "world";
        final int rf = 7;
        return arg -> {
            int count = ((Integer) arg).intValue();
            StringBuilder sb = new StringBuilder(64);
            int acc = 0;
            for (int i = 0; i < count; i++) {
                sb.setLength(0);
                sb.append("{ a: ").append(la + i)
                    .append(", b: \"").append(lb)
                    .append("\", c: ").append(lc)
                    .append(", d: ").append(rd)
                    .append(", e: \"").append(re)
                    .append("\", f: ").append(rf + i)
                    .append(" }");
                acc += sb.length();
            }
            return acc;
        };
    }
}
