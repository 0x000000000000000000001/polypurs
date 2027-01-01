package ffi.Test.ForeignObjectFromFoldable1000;

import java.util.HashMap;
import java.util.function.Function;

public final class ForeignObjectFromFoldable1000FFICheatcodeFfi {
    private ForeignObjectFromFoldable1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String[] keys = new String[n];
        final int[] vals = new int[n];
        for (int i = 0; i < n; i++) {
            keys[i] = "k" + i;
            vals[i] = i + 1;
        }
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), keys.length);
            HashMap<String, Integer> obj = new HashMap<>(count * 2);
            for (int i = 0; i < count; i++) {
                obj.put(keys[i], vals[i]);
            }
            int total = obj.size();
            for (Integer v : obj.values()) {
                total += v;
            }
            return total;
        };
    }
}
