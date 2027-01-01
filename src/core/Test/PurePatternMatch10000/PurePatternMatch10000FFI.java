package ffi.Test.PurePatternMatch10000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class PurePatternMatch10000FFIFfi {
    private PurePatternMatch10000FFIFfi() {}

    private sealed interface Op permits Lit, Neg, Add, Sub, Mul, Select {}
    private record Lit(int x) implements Op {}
    private record Neg(int x) implements Op {}
    private record Add(int a, int b) implements Op {}
    private record Sub(int a, int b) implements Op {}
    private record Mul(int a, int b) implements Op {}
    private record Select(int c, int t, int f) implements Op {}

    private static Op mkOp(int i) {
        return switch (i % 6) {
            case 0 -> new Lit(i % 97);
            case 1 -> new Neg(i % 53);
            case 2 -> new Add(i % 41, i % 29);
            case 3 -> new Sub(i % 83, i % 19);
            case 4 -> new Mul(i % 17, (i % 13) + 1);
            default -> new Select(i % 3, i % 61, i % 37);
        };
    }

    private static int evalOp(Op op) {
        if (op instanceof Lit lit) return lit.x();
        if (op instanceof Neg neg) return -neg.x();
        if (op instanceof Add add) return add.a() + add.b();
        if (op instanceof Sub sub) return sub.a() - sub.b();
        if (op instanceof Mul mul) return mul.a() * mul.b();
        Select sel = (Select) op;
        return sel.c() == 0 ? sel.t() : sel.f();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Op> ops = IntStream.range(0, Math.max(0, size))
            .mapToObj(PurePatternMatch10000FFIFfi::mkOp)
            .toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), ops.size());
            List<Op> slice = count == ops.size() ? ops : ops.subList(0, count);
            return slice.stream().reduce(0, (acc, op) -> acc + evalOp(op), Integer::sum);
        };
    }
}
