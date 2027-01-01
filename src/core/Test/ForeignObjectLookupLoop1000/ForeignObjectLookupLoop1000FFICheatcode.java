package ffi.Test.ForeignObjectLookupLoop1000;

import java.util.HashMap;
import java.util.function.Function;

public final class ForeignObjectLookupLoop1000FFICheatcodeFfi {
    private ForeignObjectLookupLoop1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final HashMap<String, Integer> obj = new HashMap<>(n * 2);
        final String[] queries = new String[n];
        for (int i = 0; i < n; i++) {
            obj.put("k" + i, i + 1);
            queries[i] = ((i & 1) == 0 ? "k" : "m") + i;
        }
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), queries.length);
            int acc = 0;
            for (int i = 0; i < count; i++) {
                Integer v = obj.get(queries[i]);
                if (v != null) acc += v;
            }
            return acc;
        };
    }
}
