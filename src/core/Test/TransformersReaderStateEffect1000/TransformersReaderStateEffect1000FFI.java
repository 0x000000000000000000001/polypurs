package ffi.Test.TransformersReaderStateEffect1000;

import java.util.function.Function;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class TransformersReaderStateEffect1000FFIFfi {
    private TransformersReaderStateEffect1000FFIFfi() {}

    private static final class IntRef {
        int value;

        IntRef(int value) {
            this.value = value;
        }
    }

    private record Env(int mul, int bias, int mask, IntRef ref) {}

    private static int stepApp(Env env, int s, int i) {
        int cur = (s * env.mul() + env.bias() + i) & env.mask();
        if (i % 4 == 0) {
            env.ref().value = (env.ref().value + cur) & env.mask();
        }
        return cur;
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            IntRef ref = new IntRef(7);
            Env env = new Env(1103515245, 12345, 1048575, ref);
            int st = 1;
            for (int i = 0; i < count; i++) {
                st = stepApp(env, st, i);
            }
            return (st + ref.value) & env.mask();
        };
    }
}
