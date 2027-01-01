package ffi.Test.TailRecMEither10000;

import java.util.function.Function;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class TailRecMEither10000FFIFfi {
    private TailRecMEither10000FFIFfi() {}

    private record Machine(int i, int a, int b) {}
    private sealed interface StepRes permits Loop, Done, Err {}
    private record Loop(Machine next) implements StepRes {}
    private record Done(int value) implements StepRes {}
    private record Err(String msg) implements StepRes {}

    private static StepRes step(int n, Machine st) {
        if (st.i() >= n) {
            return new Done((st.a() * 7 + st.b() * 13) % 1000003);
        }
        if (st.a() < 0) {
            return new Err("neg");
        }
        int nextA = (st.a() + st.b() + st.i()) % 1000003;
        int nextB = (st.b() * 3 + st.a() + 1) % 1000003;
        return new Loop(new Machine(st.i() + 1, nextA, nextB));
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            Machine st = new Machine(0, 1, 2);
            while (true) {
                StepRes res = step(count, st);
                if (res instanceof Loop loop) {
                    st = loop.next();
                } else if (res instanceof Done done) {
                    return done.value();
                } else {
                    return -1;
                }
            }
        };
    }
}
