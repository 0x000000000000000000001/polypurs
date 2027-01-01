package ffi.Test.RecordSetMedium1000;

import java.util.function.Function;

public final class RecordSetMedium1000FFICheatcodeFfi {
    private RecordSetMedium1000FFICheatcodeFfi() {}

    private static final class Medium {
        int a, b, c, d, e, f, g, h;

        Medium(int a, int b, int c, int d, int e, int f, int g, int h) {
            this.a = a;
            this.b = b;
            this.c = c;
            this.d = d;
            this.e = e;
            this.f = f;
            this.g = g;
            this.h = h;
        }

        Medium copy() {
            return new Medium(a, b, c, d, e, f, g, h);
        }
    }

    private static int sumMedium(Medium r) {
        return r.a + r.b + r.c + r.d + r.e + r.f + r.g + r.h;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Medium input = new Medium(1, 2, 3, 4, 5, 6, 7, 8);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Medium result = input.copy();
            for (int i = 0; i < count; i++) result.h++;
            return sumMedium(result) + sumMedium(input);
        };
    }
}
