package ffi.Test.PureListCons100000;

import java.util.function.Function;

public final class PureListCons100000FFIFfi {
    private PureListCons100000FFIFfi() {}

    private sealed interface IntList permits Nil, Cons {}
    private record Nil() implements IntList {}
    private record Cons(int head, IntList tail) implements IntList {}

    @FunctionalInterface
    private interface IndexedFold {
        int apply(int idx, int acc, int value);
    }

    private static IntList buildList(int count) {
        IntList acc = new Nil();
        for (int n = count; n > 0; n--) {
            acc = new Cons((n % 1000) + 1, acc);
        }
        return acc;
    }

    private static int foldList(IndexedFold f, int init, IntList list) {
        int acc = init;
        int idx = 0;
        IntList cur = list;
        while (cur instanceof Cons cons) {
            acc = f.apply(idx, acc, cons.head());
            cur = cons.tail();
            idx++;
        }
        return acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            IntList list = buildList(count);
            return foldList((idx, total, x) -> total + (1 + (idx % 2)) * x, 0, list);
        };
    }
}
