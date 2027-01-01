package ffi.Test.SimGameOfLife32;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class SimGameOfLife32FFIFfi {
    private static final long MOD = 1_000_003L;
    private static final int GRID_SIZE = 32;

    private SimGameOfLife32FFIFfi() {}

    private static List<Integer> buildGrid(int side) {
        return IntStream.range(0, side * side)
            .mapToObj(i -> Math.floorMod(i * 17 + 3, 5) < 2 ? 1 : 0)
            .toList();
    }

    private static List<Integer> stepGrid(int side, List<Integer> cur) {
        int mask = side - 1;
        return IntStream.range(0, side * side)
            .mapToObj(idx -> {
                int y = idx / side;
                int x = idx % side;
                int ym = (y == 0 ? mask : y - 1) * side;
                int y0 = y * side;
                int yp = (y == mask ? 0 : y + 1) * side;
                int xm = x == 0 ? mask : x - 1;
                int xp = x == mask ? 0 : x + 1;
                int nb = cur.get(ym + xm)
                    + cur.get(ym + x)
                    + cur.get(ym + xp)
                    + cur.get(y0 + xm)
                    + cur.get(y0 + xp)
                    + cur.get(yp + xm)
                    + cur.get(yp + x)
                    + cur.get(yp + xp);
                int selfCell = cur.get(y0 + x);
                return (nb == 3 || (selfCell == 1 && nb == 2)) ? 1 : 0;
            })
            .toList();
    }

    private static int run(List<Integer> initial, int side, int count) {
        int gens = Math.max(0, count);
        List<Integer> grid = initial;
        for (int g = 0; g < gens; g++) {
            grid = stepGrid(side, grid);
        }
        long acc = 0L;
        int total = side * side;
        for (int i = 0; i < total; i++) {
            acc = Math.floorMod(acc + (long) grid.get(i) * (i + 1L), MOD);
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> initial = buildGrid(GRID_SIZE);
        return countObj -> {
            int count = (Integer) countObj;
            return run(initial, GRID_SIZE, count);
        };
    }
}
