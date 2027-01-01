package ffi.Test.RecordSetLarge1000;

import java.util.function.Function;

public final class RecordSetLarge1000FFIFfi {
    private RecordSetLarge1000FFIFfi() {}

    private record Large(
        int a, int b, int c, int d,
        int e, int f, int g, int h,
        int i, int j, int k, int l,
        int m, int n, int o, int p
    ) {}

    private static int sumLarge(Large r) {
        return r.a() + r.b() + r.c() + r.d()
            + r.e() + r.f() + r.g() + r.h()
            + r.i() + r.j() + r.k() + r.l()
            + r.m() + r.n() + r.o() + r.p();
    }

    private static Large updateLarge(int count, Large r) {
        Large result = r;
        for (int idx = 0; idx < count; idx++) {
            result = new Large(
                result.a(), result.b(), result.c(), result.d(),
                result.e(), result.f(), result.g(), result.h(),
                result.i(), result.j(), result.k(), result.l(),
                result.m(), result.n(), result.o(), result.p() + 1);
        }
        return result;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Large input = new Large(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Large result = updateLarge(count, input);
            return sumLarge(result) + sumLarge(input);
        };
    }
}
