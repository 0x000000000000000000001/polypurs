package ffi.Test.ForeignObjectUnion1000;

import java.util.HashMap;
import java.util.function.Function;

public final class ForeignObjectUnion1000FFICheatcodeFfi {
    private ForeignObjectUnion1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int half = n / 2;
        final HashMap<String, Integer> left = new HashMap<>(n * 2);
        final HashMap<String, Integer> right = new HashMap<>(n * 2);
        for (int i = 0; i < n; i++) {
            left.put("k" + i, i + 1);
            right.put("k" + (i + half), i + 10001);
        }
        return countObj -> {
            HashMap<String, Integer> merged = new HashMap<>((left.size() + right.size()) * 2);
            merged.putAll(right);
            merged.putAll(left);
            int total = merged.size();
            for (Integer v : merged.values()) {
                total += v;
            }
            return total;
        };
    }
}
