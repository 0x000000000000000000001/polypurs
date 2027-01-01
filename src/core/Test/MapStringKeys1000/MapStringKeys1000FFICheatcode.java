package ffi.Test.MapStringKeys1000;

import java.util.HashMap;
import java.util.Iterator;
import java.util.Map;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class MapStringKeys1000FFICheatcodeFfi {
    private MapStringKeys1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final String[] paK = new String[500];
        final int[] paV = new int[500];
        final String[] pbK = new String[500];
        final int[] pbV = new int[500];
        final String[] qs = new String[1000];
        for (int i = 0; i < 500; i++) {
            paK[i] = "key_" + ((i * 37) % 500);
            paV[i] = i + 1;
            pbK[i] = "key_" + (250 + ((i * 41) % 500));
            pbV[i] = i * 2 + 3;
        }
        for (int i = 0; i < 1000; i++) {
            qs[i] = "key_" + ((i * 53) % 800);
        }
        return ignored -> {
            HashMap<String, int[]> m = new HashMap<>(1024);
            for (int i = 0; i < 500; i++) {
                String k = paK[i];
                int[] box = m.get(k);
                if (box == null) {
                    m.put(k, new int[] { paV[i] });
                } else {
                    box[0] += paV[i];
                }
            }
            for (int i = 0; i < 500; i++) {
                String k = pbK[i];
                int[] box = m.get(k);
                if (box == null) {
                    m.put(k, new int[] { pbV[i] });
                } else {
                    box[0] += pbV[i];
                }
            }
            int foldSum = 0;
            Iterator<Map.Entry<String, int[]>> it = m.entrySet().iterator();
            while (it.hasNext()) {
                Map.Entry<String, int[]> e = it.next();
                String k = e.getKey();
                int v = e.getValue()[0];
                if (k.length() >= 5 && (v & 1) == 1) {
                    foldSum = (foldSum + k.length() + v) % 1000003;
                } else {
                    it.remove();
                }
            }
            int hitSum = 0;
            for (int i = 0; i < 1000; i++) {
                int[] box = m.get(qs[i]);
                if (box != null) {
                    hitSum += box[0];
                }
            }
            return (hitSum + foldSum) % 1000003;
        };
    }
}
