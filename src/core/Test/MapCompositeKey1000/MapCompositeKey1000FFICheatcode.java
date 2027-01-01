package ffi.Test.MapCompositeKey1000;

import java.util.HashMap;
import java.util.Map;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class MapCompositeKey1000FFICheatcodeFfi {
    private MapCompositeKey1000FFICheatcodeFfi() {}

    private static final class Key {
        final int a;
        final String b;
        final int hash;

        Key(int a, String b) {
            this.a = a;
            this.b = b;
            this.hash = 31 * a + b.hashCode();
        }

        @Override
        public int hashCode() {
            return hash;
        }

        @Override
        public boolean equals(Object o) {
            if (this == o) {
                return true;
            }
            if (!(o instanceof Key other)) {
                return false;
            }
            return a == other.a && b.equals(other.b);
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final Key[] ks = new Key[n];
        for (int i = 0; i < n; i++) {
            ks[i] = new Key((i * 19) % 97, "tag_" + (i % 29));
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            HashMap<Key, int[]> m = new HashMap<>(1024);
            for (int i = 0; i < count; i++) {
                Key k = ks[i];
                int[] box = m.get(k);
                if (box == null) {
                    m.put(k, new int[] { 1 });
                } else {
                    box[0]++;
                }
            }
            int delN = Math.min(200, count);
            for (int i = 0; i < delN; i++) {
                Key k = ks[i];
                int[] box = m.get(k);
                if (box != null && (box[0] % 3) == 0) {
                    m.remove(k);
                }
            }
            int hitSum = 0;
            for (int i = 0; i < count; i++) {
                int[] box = m.get(ks[i]);
                if (box != null) {
                    hitSum += box[0];
                }
            }
            int foldSum = 0;
            for (Map.Entry<Key, int[]> e : m.entrySet()) {
                foldSum = (foldSum + e.getKey().a * 7 + e.getValue()[0]) % 1000003;
            }
            return (hitSum + foldSum) % 1000003;
        };
    }
}
