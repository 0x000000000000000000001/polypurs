package ffi.Test.TransformersStateExceptEval1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TransformersStateExceptEval1000FFICheatcodeFfi {
    private TransformersStateExceptEval1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] ops = new int[n];
        for (int i = 0; i < n; i++) {
            ops[i] = (i * 37 + 13) % 997;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int r0 = 42;
            int r1 = 43;
            int acc = 0;
            for (int i = 0; i < count; i++) {
                int op = ops[i];
                int kind = op % 5;
                if (kind == 0) {
                    int nr0 = (r0 + op * 3 + 7) % 1000003;
                    acc = (acc + r0) % 1000003;
                    r0 = nr0;
                } else if (kind == 1) {
                    int nr1 = (r1 + r0 + 11) % 1000003;
                    acc = (acc + r1) % 1000003;
                    r1 = nr1;
                } else if (kind == 2) {
                    r0 = (r0 * 3 + r1 + 1) % 1000003;
                } else if (kind == 3) {
                    acc = (acc + (op % 15 == 3 ? 17 : op)) % 1000003;
                } else {
                    int t = r0;
                    acc = (acc + r0 + r1) % 1000003;
                    r0 = r1;
                    r1 = t;
                }
            }
            return (acc + r0 * 7 + r1 * 13) % 1000003;
        };
    }
}
