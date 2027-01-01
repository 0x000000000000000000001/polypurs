package ffi.Test.RecordMergeShow1000;

import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class RecordMergeShow1000FFIFfi {
    private RecordMergeShow1000FFIFfi() {}

    private record LeftRec(int a, String b, boolean c) {}
    private record RightRec(int d, String e, int f) {}
    private record MergedRec(int a, String b, boolean c, int d, String e, int f) {}

    private static MergedRec merge(LeftRec l, RightRec r) {
        return new MergedRec(l.a(), l.b(), l.c(), r.d(), r.e(), r.f());
    }

    private static String showRecord(MergedRec m) {
        return "{ a: " + m.a()
            + ", b: \"" + m.b()
            + "\", c: " + m.c()
            + ", d: " + m.d()
            + ", e: \"" + m.e()
            + "\", f: " + m.f() + " }";
    }

    public static Function<Object, Object> makeAction(int size) {
        final LeftRec l = new LeftRec(1, "hello", true);
        final RightRec r = new RightRec(42, "world", 7);
        return arg -> {
            int count = ((Integer) arg).intValue();
            return IntStream.range(0, count)
                .map(i -> {
                    LeftRec li = new LeftRec(l.a() + i, l.b(), l.c());
                    RightRec ri = new RightRec(r.d(), r.e(), r.f() + i);
                    return showRecord(merge(li, ri)).length();
                })
                .sum();
        };
    }
}
