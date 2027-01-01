package ffi.Test.NumImageBlur32;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumImageBlur32FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private NumImageBlur32FFICheatcodeFfi() {}

    private static int[] buildImage(int sz) {
        int total = sz * sz;
        int[] img = new int[total];
        for (int i = 0; i < total; i++) {
            img[i] = Math.floorMod(i * 53 + 17, 256);
        }
        return img;
    }

    private static int run(int sz, int[] src) {
        if (sz < 3 || src.length < sz * sz) {
            return 0;
        }
        int[] blur = new int[sz * sz];
        for (int y = 1; y < sz - 1; y++) {
            int r0 = (y - 1) * sz;
            int r1 = y * sz;
            int r2 = (y + 1) * sz;
            for (int x = 1; x < sz - 1; x++) {
                blur[r1 + x] = (src[r0 + x - 1]
                    + src[r0 + x] * 2
                    + src[r0 + x + 1]
                    + src[r1 + x - 1] * 2
                    + src[r1 + x] * 4
                    + src[r1 + x + 1] * 2
                    + src[r2 + x - 1]
                    + src[r2 + x] * 2
                    + src[r2 + x + 1])
                    / 16;
            }
        }
        long acc = 0L;
        for (int y = 1; y < sz - 1; y++) {
            int r0 = (y - 1) * sz;
            int r1 = y * sz;
            int r2 = (y + 1) * sz;
            for (int x = 1; x < sz - 1; x++) {
                int gx = (blur[r0 + x + 1] + blur[r1 + x + 1] * 2 + blur[r2 + x + 1])
                    - (blur[r0 + x - 1] + blur[r1 + x - 1] * 2 + blur[r2 + x - 1]);
                int gy = (blur[r2 + x - 1] + blur[r2 + x] * 2 + blur[r2 + x + 1])
                    - (blur[r0 + x - 1] + blur[r0 + x] * 2 + blur[r0 + x + 1]);
                long mag = Math.abs(gx) + Math.abs(gy);
                acc = (acc * 3L + mag) % MOD;
            }
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int sz0 = Math.max(0, size);
        final int[] img = buildImage(sz0);
        return countObj -> {
            int sz = Math.min(Math.max(0, (Integer) countObj), sz0);
            return run(sz, img);
        };
    }
}
