package ffi.Test.MapUnionWithAsymmetric2000;

import java.util.HashMap;
import java.util.function.Function;

public final class MapUnionWithAsymmetric2000FFICheatcodeFfi {
    private static final int MOD = 1_000_000_007;

    private static final class Entry {
        final String k;
        final int v;

        Entry(String k, int v) {
            this.k = k;
            this.v = v;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        int n = Math.max(0, size);
        Entry[][] deltas = new Entry[n][];
        for (int i = 0; i < n; i++) {
            String k1 = "sym_" + ((i * 11 + 3) % 503);
            int v1 = (i % 17) + 1;
            String k2 = "sym_" + ((i * 7 + 1) % 503);
            int v2 = (i % 13) + 1;
            if (k1.equals(k2)) {
                deltas[i] = new Entry[] { new Entry(k2, v2) };
            } else {
                deltas[i] = new Entry[] { new Entry(k1, v1), new Entry(k2, v2) };
            }
        }
        return countObj -> {
            int count = Math.min(Math.max(0, (Integer) countObj), deltas.length);
            HashMap<String, Integer> merged = new HashMap<>(700);
            for (int i = 0; i < count; i++) {
                Entry[] row = deltas[i];
                for (int j = 0; j < row.length; j++) {
                    Entry e = row[j];
                    Integer prev = merged.get(e.k);
                    merged.put(e.k, prev == null ? e.v : prev + e.v);
                }
            }
            int total = 0;
            for (Integer v : merged.values()) {
                total = (total + v) % MOD;
            }
            return total + merged.size();
        };
    }
}
