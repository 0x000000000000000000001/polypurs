package ffi.Test.NumImageBlur32;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumImageBlur32FFIFfi {
    private static final long MOD = 1_000_003L;

    private NumImageBlur32FFIFfi() {}

    private static List<Integer> buildImage(int sz) {
        return IntStream.range(0, sz * sz)
            .mapToObj(i -> Math.floorMod(i * 53 + 17, 256))
            .toList();
    }

    private static int run(int sz, List<Integer> img) {
        if (sz < 3 || img.size() < sz * sz) {
            return 0;
        }
        List<Integer> blur = IntStream.range(0, sz * sz)
            .mapToObj(idx -> {
                int y = idx / sz;
                int x = idx % sz;
                if (y == 0 || y + 1 >= sz || x == 0 || x + 1 >= sz) {
                    return 0;
                }
                int r0 = (y - 1) * sz;
                int r1 = y * sz;
                int r2 = (y + 1) * sz;
                return (img.get(r0 + x - 1)
                    + img.get(r0 + x) * 2
                    + img.get(r0 + x + 1)
                    + img.get(r1 + x - 1) * 2
                    + img.get(r1 + x) * 4
                    + img.get(r1 + x + 1) * 2
                    + img.get(r2 + x - 1)
                    + img.get(r2 + x) * 2
                    + img.get(r2 + x + 1))
                    / 16;
            })
            .toList();

        long acc = 0L;
        for (int y = 1; y < sz - 1; y++) {
            int r0 = (y - 1) * sz;
            int r1 = y * sz;
            int r2 = (y + 1) * sz;
            for (int x = 1; x < sz - 1; x++) {
                int gx = (blur.get(r0 + x + 1) + blur.get(r1 + x + 1) * 2 + blur.get(r2 + x + 1))
                    - (blur.get(r0 + x - 1) + blur.get(r1 + x - 1) * 2 + blur.get(r2 + x - 1));
                int gy = (blur.get(r2 + x - 1) + blur.get(r2 + x) * 2 + blur.get(r2 + x + 1))
                    - (blur.get(r0 + x - 1) + blur.get(r0 + x) * 2 + blur.get(r0 + x + 1));
                long mag = Math.abs(gx) + Math.abs(gy);
                acc = Math.floorMod(acc * 3L + mag, MOD);
            }
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int sz0 = Math.max(0, size);
        final List<Integer> img = buildImage(sz0);
        return countObj -> {
            int sz = Math.min(Math.max(0, (Integer) countObj), sz0);
            return run(sz, img);
        };
    }
}
