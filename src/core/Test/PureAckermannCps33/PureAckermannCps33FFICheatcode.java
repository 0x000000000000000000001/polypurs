package ffi.Test.PureAckermannCps33;

import java.util.Arrays;
import java.util.function.Function;

public final class PureAckermannCps33FFICheatcodeFfi {
    private PureAckermannCps33FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int[] stack = new int[128];
            int sp = 0;
            stack[sp++] = ((Number) countObj).intValue();
            int n = 3;
            while (sp > 0) {
                int m = stack[--sp];
                if (m == 0) {
                    n = n + 1;
                } else if (n == 0) {
                    stack[sp++] = m - 1;
                    n = 1;
                } else {
                    if (sp + 2 > stack.length) {
                        stack = Arrays.copyOf(stack, stack.length * 2);
                    }
                    stack[sp++] = m - 1;
                    stack[sp++] = m;
                    n = n - 1;
                }
            }
            return n;
        };
    }
}
