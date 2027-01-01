package ffi.Test.SetOps1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class SetOps1000FFICheatcodeFfi {
    private SetOps1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] as = new int[n];
        final int[] bs = new int[n];
        final int[] qs = new int[n];
        int maxVal = 0;
        for (int i = 0; i < n; i++) {
            int a = (i * 37 + 11) % 1500;
            int b = 500 + ((i * 43 + 7) % 1500);
            int q = (i * 29) % 2200;
            as[i] = a;
            bs[i] = b;
            qs[i] = q;
            if (a > maxVal) maxVal = a;
            if (b > maxVal) maxVal = b;
            if (q > maxVal) maxVal = q;
        }
        final int domain = maxVal + 1;
        return arg -> {
            int count = ((Integer) arg).intValue();
            boolean[] sa = new boolean[domain];
            boolean[] sb = new boolean[domain];
            for (int i = 0; i < count; i++) {
                sa[as[i]] = true;
                sb[bs[i]] = true;
            }
            int suSize = 0;
            int s1 = 0;
            int s2 = 0;
            for (int x = 0; x < domain; x++) {
                boolean inA = sa[x];
                boolean inB = sb[x];
                if (inA || inB) {
                    suSize++;
                }
                if (inA) {
                    if (inB) {
                        s1 = (s1 + x) % 1000003;
                    } else {
                        s2 = (s2 + x) % 1000003;
                    }
                }
            }
            int hits = 0;
            for (int i = 0; i < count; i++) {
                int x = qs[i];
                if (sa[x] || sb[x]) {
                    hits++;
                }
            }
            return (hits * 13 + s1 + s2 + suSize) % 1000003;
        };
    }
}
