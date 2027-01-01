package ffi.Test.RecordBuilderRowOps1000;

import java.util.HashMap;
import java.util.Map;
import java.util.function.Function;
import java.util.function.UnaryOperator;

// FP-style native Java implementation (composable record builder transforms); fixtures prepared once.
public final class RecordBuilderRowOps1000FFIFfi {
    private RecordBuilderRowOps1000FFIFfi() {}

    private record BaseRec(int a, String b, int c, boolean d) {}
    private record BuiltRec(int a, String b, int count, int extra, String tag) {}

    private static UnaryOperator<Map<String, Object>> merge(String k, Object v) {
        return m -> {
            Map<String, Object> next = new HashMap<>(m);
            next.put(k, v);
            return next;
        };
    }

    private static UnaryOperator<Map<String, Object>> delete(String k) {
        return m -> {
            Map<String, Object> next = new HashMap<>(m);
            next.remove(k);
            return next;
        };
    }

    private static UnaryOperator<Map<String, Object>> rename(String from, String to) {
        return m -> {
            Map<String, Object> next = new HashMap<>(m);
            next.put(to, next.remove(from));
            return next;
        };
    }

    private static UnaryOperator<Map<String, Object>> modifyInt(String k, Function<Integer, Integer> f) {
        return m -> {
            Map<String, Object> next = new HashMap<>(m);
            next.put(k, f.apply((Integer) next.get(k)));
            return next;
        };
    }

    public static Function<Object, Object> makeAction(int size) {
        final BaseRec base = new BaseRec(10, "alpha", 99, true);
        final Map<String, Object> baseMap = Map.of("a", base.a(), "b", base.b(), "c", base.c(), "d", base.d());
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 0; i < count; i++) {
                final int step = i;
                Function<Map<String, Object>, Map<String, Object>> pipeline = merge("tag", "v1")
                    .andThen(delete("d"))
                    .andThen(rename("c", "count"))
                    .andThen(modifyInt("a", x -> x + step))
                    .andThen(merge("extra", step * 3 + 1));
                Map<String, Object> out = pipeline.apply(baseMap);
                BuiltRec built = new BuiltRec(
                    (Integer) out.get("a"),
                    (String) out.get("b"),
                    (Integer) out.get("count"),
                    (Integer) out.get("extra"),
                    (String) out.get("tag")
                );
                BuiltRec exp = new BuiltRec(base.a() + i, base.b(), base.c(), i * 3 + 1, "v1");
                int eq = built.equals(exp) ? 1 : 0;
                acc = (acc + built.a() + built.extra() + eq) % 1000003;
            }
            return acc;
        };
    }
}
