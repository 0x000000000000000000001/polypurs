package ffi.Test.TypeclassPolyDispatch10000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TypeclassPolyDispatch10000FFICheatcodeFfi {
    private TypeclassPolyDispatch10000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] ints = new int[n];
        final double[] nums = new double[n];
        final int[] px = new int[n];
        final int[] py = new int[n];
        for (int i = 0; i < n; i++) {
            ints[i] = (i * 13 + 5) % 97;
            double a = (i & 1) == 0 ? 1.5 : 0.5;
            double b = (i % 5) == 0 ? 2.0 : 0.25;
            nums[i] = a + b;
            px[i] = i % 53;
            py[i] = (i * 7) % 41;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int s1 = 0;
            double s2 = 0.0;
            int s3 = 0;
            int sx = 0;
            int sy = 0;
            for (int i = 0; i < count; i++) {
                s1 += ints[i];
                s2 += nums[i];
                s3 += ints[i];
                sx = (sx + px[i]) % 1000003;
                sy = (sy + py[i]) % 1000003;
            }
            return ((s1 % 1000003) + (((int) Math.floor(s2)) % 1000003) + (s3 % 1000003) + ((sx + sy) % 1000003)) % 1000003;
        };
    }
}
