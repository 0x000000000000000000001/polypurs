package ffi.Test.GeomRectSweep500;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GeomRectSweep500FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private GeomRectSweep500FFICheatcodeFfi() {}

    private static final class EventArrays {
        final int[] x;
        final int[] y1;
        final int[] y2;
        final int[] delta;

        EventArrays(int[] x, int[] y1, int[] y2, int[] delta) {
            this.x = x;
            this.y1 = y1;
            this.y2 = y2;
            this.delta = delta;
        }
    }

    private static EventArrays buildEvents(int rectCount) {
        int m = rectCount * 2;
        int[] x = new int[m];
        int[] y1 = new int[m];
        int[] y2 = new int[m];
        int[] delta = new int[m];
        int idx = 0;
        for (int i = 0; i < rectCount; i++) {
            int x1 = (i * 37 + 11) % 420;
            int ry1 = (i * 53 + 7) % 420;
            int w = 10 + (i * 19 + 3) % 70;
            int h = 10 + (i * 23 + 5) % 70;
            x[idx] = x1;
            y1[idx] = ry1;
            y2[idx] = ry1 + h;
            delta[idx] = 1;
            idx++;
            x[idx] = x1 + w;
            y1[idx] = ry1;
            y2[idx] = ry1 + h;
            delta[idx] = -1;
            idx++;
        }
        return new EventArrays(x, y1, y2, delta);
    }

    private static int run(EventArrays events, int count) {
        int m = Math.min(Math.max(0, count) * 2, events.x.length);
        long[] order = new long[m];
        int[] ex = events.x;
        for (int i = 0; i < m; i++) {
            order[i] = (((long) ex[i]) << 32) | (i & 0xffffffffL);
        }
        Arrays.sort(order);

        int[] ey1 = events.y1;
        int[] ey2 = events.y2;
        int[] edelta = events.delta;
        int[] cover = new int[500];
        int prevX = 0;
        long active = 0L;
        long area = 0L;
        for (int k = 0; k < m; k++) {
            int idx = (int) order[k];
            int evX = ex[idx];
            area = (area + (long) (evX - prevX) * active) % MOD;
            int startY = ey1[idx];
            int endY = ey2[idx];
            int d = edelta[idx];
            for (int y = startY; y < endY; y++) {
                int c = cover[y];
                int c2 = c + d;
                cover[y] = c2;
                if (c == 0 && c2 > 0) {
                    active++;
                } else if (c > 0 && c2 == 0) {
                    active--;
                }
            }
            prevX = evX;
        }
        return (int) area;
    }

    public static Function<Object, Object> makeAction(int size) {
        final EventArrays events = buildEvents(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(events, count);
        };
    }
}
