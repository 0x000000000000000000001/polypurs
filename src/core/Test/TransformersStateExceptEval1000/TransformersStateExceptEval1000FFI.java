package ffi.Test.TransformersStateExceptEval1000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class TransformersStateExceptEval1000FFIFfi {
    private TransformersStateExceptEval1000FFIFfi() {}

    private record VmState(int r0, int r1, int acc) {}
    private sealed interface VmRes permits Ok, Err {}
    private record Ok(VmState st) implements VmRes {}
    private record Err(String msg) implements VmRes {}

    private static VmRes stepVm(VmState st, int op) {
        return switch (op % 5) {
            case 0 -> new Ok(new VmState((st.r0() + op * 3 + 7) % 1000003, st.r1(), (st.acc() + st.r0()) % 1000003));
            case 1 -> new Ok(new VmState(st.r0(), (st.r1() + st.r0() + 11) % 1000003, (st.acc() + st.r1()) % 1000003));
            case 2 -> new Ok(new VmState((st.r0() * 3 + st.r1() + 1) % 1000003, st.r1(), st.acc()));
            case 3 -> {
                VmRes inner = (op % 15 == 3)
                    ? new Err("trap")
                    : new Ok(new VmState(st.r0(), st.r1(), (st.acc() + op) % 1000003));
                yield (inner instanceof Err)
                    ? new Ok(new VmState(st.r0(), st.r1(), (st.acc() + 17) % 1000003))
                    : inner;
            }
            default -> new Ok(new VmState(st.r1(), st.r0(), (st.acc() + st.r0() + st.r1()) % 1000003));
        };
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> ops = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> (i * 37 + 13) % 997)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> slice = count == ops.size() ? ops : ops.subList(0, count);
            VmRes res = new Ok(new VmState(42, 43, 0));
            for (int op : slice) {
                if (res instanceof Ok ok) {
                    res = stepVm(ok.st(), op);
                } else {
                    break;
                }
            }
            if (res instanceof Ok ok) {
                VmState s = ok.st();
                return (s.acc() + s.r0() * 7 + s.r1() * 13) % 1000003;
            }
            return -1;
        };
    }
}
