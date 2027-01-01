package ffi.Test.SimGameOfLife32;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class SimGameOfLife32FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;
    private static final int GRID_SIZE = 32;

    private SimGameOfLife32FFICheatcodeFfi() {}

    private static byte[] buildGrid(int side) {
        int total = side * side;
        byte[] out = new byte[total];
        for (int i = 0; i < total; i++) {
            out[i] = (byte) (((i * 17 + 3) % 5 < 2) ? 1 : 0);
        }
        return out;
    }

    private static int run(byte[] initial, int side, int count) {
        int gens = Math.max(0, count);
        int total = side * side;
        int mask = side - 1;
        byte[] cur = initial.clone();
        byte[] nxt = new byte[total];
        for (int g = 0; g < gens; g++) {
            for (int y = 0; y < side; y++) {
                int ym = (y == 0 ? mask : y - 1) * side;
                int y0 = y * side;
                int yp = (y == mask ? 0 : y + 1) * side;
                for (int x = 0; x < side; x++) {
                    int xm = x == 0 ? mask : x - 1;
                    int xp = x == mask ? 0 : x + 1;
                    int nb = cur[ym + xm]
                        + cur[ym + x]
                        + cur[ym + xp]
                        + cur[y0 + xm]
                        + cur[y0 + xp]
                        + cur[yp + xm]
                        + cur[yp + x]
                        + cur[yp + xp];
                    nxt[y0 + x] = (byte) ((nb == 3 || (cur[y0 + x] == 1 && nb == 2)) ? 1 : 0);
                }
            }
            byte[] tmp = cur;
            cur = nxt;
            nxt = tmp;
        }
        long acc = 0L;
        for (int i = 0; i < total; i++) {
            acc = (acc + (long) cur[i] * (i + 1L)) % MOD;
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final byte[] initial = buildGrid(GRID_SIZE);
        return countObj -> {
            int count = (Integer) countObj;
            return run(initial, GRID_SIZE, count);
        };
    }
}
