package ffi.Test.ForeignObjectMapFilter1000;

import java.util.HashMap;
import java.util.Map;
import java.util.function.Function;

public final class ForeignObjectMapFilter1000FFICheatcodeFfi {
    private ForeignObjectMapFilter1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final HashMap<String, Integer> obj = new HashMap<>(n * 2);
        for (int i = 0; i < n; i++) {
            obj.put("k" + i, i + 1);
        }
        return countObj -> {
            HashMap<String, Integer> out = new HashMap<>(obj.size());
            for (Map.Entry<String, Integer> entry : obj.entrySet()) {
                int v = entry.getValue() * 3 + 1;
                if ((v & 1) == 0) out.put(entry.getKey(), v);
            }
            int total = out.size();
            for (Integer v : out.values()) {
                total += v;
            }
            return total;
        };
    }
}
