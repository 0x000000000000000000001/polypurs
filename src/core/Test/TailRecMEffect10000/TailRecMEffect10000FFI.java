package ffi.Test.TailRecMEffect10000;

import java.util.function.Function;
import java.util.function.IntFunction;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class TailRecMEffect10000FFIFfi {
    private TailRecMEffect10000FFIFfi() {}

    private static final class IntRef {
        int value;

        IntRef(int value) {
            this.value = value;
        }
    }

    private sealed interface Step permits Loop, Done {}
    private record Loop(int next) implements Step {}
    private record Done(int value) implements Step {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            IntRef ref = new IntRef(1);
            IntFunction<Step> step = i -> {
                if (i >= count) {
                    return new Done(ref.value);
                }
                ref.value = (ref.value * 3 + i + 7) % 1000003;
                return new Loop(i + 1);
            };
            int cur = 0;
            while (true) {
                Step res = step.apply(cur);
                if (res instanceof Done done) {
                    return done.value();
                }
                cur = ((Loop) res).next();
            }
        };
    }
}
