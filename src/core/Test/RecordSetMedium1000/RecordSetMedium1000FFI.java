package ffi.Test.RecordSetMedium1000;

import java.util.function.Function;

public final class RecordSetMedium1000FFIFfi {
    private RecordSetMedium1000FFIFfi() {}

    private record Medium(int a, int b, int c, int d, int e, int f, int g, int h) {}

    private static int sumMedium(Medium r) {
        return r.a() + r.b() + r.c() + r.d() + r.e() + r.f() + r.g() + r.h();
    }

    private static Medium updateMedium(int count, Medium r) {
        Medium result = r;
        for (int i = 0; i < count; i++) {
            result = new Medium(result.a(), result.b(), result.c(), result.d(),
                result.e(), result.f(), result.g(), result.h() + 1);
        }
        return result;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Medium input = new Medium(1, 2, 3, 4, 5, 6, 7, 8);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Medium result = updateMedium(count, input);
            return sumMedium(result) + sumMedium(input);
        };
    }
}
