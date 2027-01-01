package ffi.Test.RecordSetLarge1000;

import java.util.function.Function;

public final class RecordSetLarge1000FFICheatcodeFfi {
    private RecordSetLarge1000FFICheatcodeFfi() {}

    private static final class Large {
        int a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p;

        Large(
            int a, int b, int c, int d,
            int e, int f, int g, int h,
            int i, int j, int k, int l,
            int m, int n, int o, int p
        ) {
            this.a = a; this.b = b; this.c = c; this.d = d;
            this.e = e; this.f = f; this.g = g; this.h = h;
            this.i = i; this.j = j; this.k = k; this.l = l;
            this.m = m; this.n = n; this.o = o; this.p = p;
        }

        Large copy() {
            return new Large(a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p);
        }
    }

    private static int sumLarge(Large r) {
        return r.a + r.b + r.c + r.d
            + r.e + r.f + r.g + r.h
            + r.i + r.j + r.k + r.l
            + r.m + r.n + r.o + r.p;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Large input = new Large(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Large result = input.copy();
            for (int idx = 0; idx < count; idx++) result.p++;
            return sumLarge(result) + sumLarge(input);
        };
    }
}
