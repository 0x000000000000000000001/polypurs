package ffi.Test.NumKMeans200;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumKMeans200FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private NumKMeans200FFICheatcodeFfi() {}

    private static final class Points {
        final double[] px;
        final double[] py;

        Points(double[] px, double[] py) {
            this.px = px;
            this.py = py;
        }
    }

    private static Points buildPoints(int n) {
        double[] px = new double[n];
        double[] py = new double[n];
        for (int i = 0; i < n; i++) {
            int cl = Math.floorMod(i, 8);
            px[i] = Math.floorMod(cl, 4) * 10.0 + (Math.floorMod(i * 37 + 11, 29) - 14) * 0.25;
            py[i] = (cl / 4) * 10.0 + (Math.floorMod(i * 53 + 7, 29) - 14) * 0.25;
        }
        return new Points(px, py);
    }

    private static int run(Points pts, int count) {
        int n = Math.min(Math.max(0, count), pts.px.length);
        double[] px = pts.px;
        double[] py = pts.py;
        double[] cx = new double[8];
        double[] cy = new double[8];
        for (int c = 0; c < 8; c++) {
            int idx = c * 19;
            if (idx < n) {
                cx[c] = px[idx];
                cy[c] = py[idx];
            }
        }
        double[] sx = new double[8];
        double[] sy = new double[8];
        int[] cnt = new int[8];
        for (int it = 0; it < 15; it++) {
            for (int c = 0; c < 8; c++) {
                sx[c] = 0.0;
                sy[c] = 0.0;
                cnt[c] = 0;
            }
            for (int i = 0; i < n; i++) {
                double x = px[i];
                double y = py[i];
                int best = 0;
                double bestD = 1.0e18;
                for (int c = 0; c < 8; c++) {
                    double dx = x - cx[c];
                    double dy = y - cy[c];
                    double d = dx * dx + dy * dy;
                    if (d < bestD) {
                        bestD = d;
                        best = c;
                    }
                }
                sx[best] += x;
                sy[best] += y;
                cnt[best]++;
            }
            for (int c = 0; c < 8; c++) {
                if (cnt[c] > 0) {
                    double inv = 1.0 / cnt[c];
                    cx[c] = sx[c] * inv;
                    cy[c] = sy[c] * inv;
                }
            }
        }
        double s = 0.0;
        for (int c = 0; c < 8; c++) {
            s += cx[c] * (c + 1.0) + cy[c] * 2.0;
        }
        long floored = (long) Math.floor(s * 100.0);
        return (int) Math.floorMod(floored + MOD, MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final Points pts = buildPoints(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(pts, count);
        };
    }
}
