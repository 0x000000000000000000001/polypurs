package ffi.Test.ClosuresComposeChain5000;

import java.util.function.Function;

// Imperative native Java implementation; stage arrays prepared once in makeAction.
public final class ClosuresComposeChain5000FFICheatcodeFfi {
    private ClosuresComposeChain5000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] sa = new int[n];
        final int[] sb = new int[n];
        final int[] sc = new int[n];
        for (int i = 0; i < n; i++) {
            sa[i] = (i * 7 + 3) % 19 + 1;
            sb[i] = (i * 13 + 5) % 97;
            sc[i] = (i * 29 + 11) % 251;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 7;
            for (int k = 10; k > 0; k--) {
                int x = acc + k;
                for (int i = 0; i < count; i++) {
                    x = ((x * sa[i] + sb[i]) ^ sc[i]) & 1048575;
                }
                acc = (acc + x) % 1000003;
            }
            return acc;
        };
    }
}
