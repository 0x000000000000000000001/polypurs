package ffi.Test.AlgoSlidingWindow5000;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class AlgoSlidingWindow5000FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private AlgoSlidingWindow5000FFICheatcodeFfi() {}

    private static int[] buildXs(int n) {
        int[] xs = new int[n];
        for (int i = 0; i < n; i++) {
            xs[i] = 1 + Math.floorMod(i * 73 + 19, 1000);
        }
        return xs;
    }

    private static int run(int[] xs, int count) {
        int n = Math.min(Math.max(0, count), xs.length);
        int k = 64;
        int[] deq = new int[n];
        int hd = 0;
        int tl = 0;
        long s1 = 0L;

        for (int i = 0; i < n; i++) {
            int v = xs[i];
            if (hd < tl && i >= k && deq[hd] <= i - k) {
                hd++;
            }
            while (tl > hd && xs[deq[tl - 1]] <= v) {
                tl--;
            }
            deq[tl++] = i;
            if (i + 1 >= k) {
                s1 = (s1 + xs[deq[hd]]) % MOD;
            }
        }

        int[] stk = new int[n + 1];
        int sp = 0;
        long best = 0L;
        for (int i = 0; i <= n; i++) {
            int h = i < n ? xs[i] : 0;
            while (sp > 0 && xs[stk[sp - 1]] > h) {
                sp--;
                long th = xs[stk[sp]];
                long width = (sp == 0) ? i : (i - stk[sp - 1] - 1);
                long area = th * width;
                if (area > best) {
                    best = area;
                }
            }
            stk[sp++] = i;
        }
        return (int) ((s1 + best) % MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int[] xs = buildXs(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(xs, count);
        };
    }
}
