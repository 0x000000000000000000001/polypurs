package ffi.Test.NumKMeans200;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumKMeans200FFIFfi {
    private static final long MOD = 1_000_003L;
    private static final Pt ZERO_PT = new Pt(0.0, 0.0);

    private NumKMeans200FFIFfi() {}

    private record Pt(double x, double y) {}

    private static List<Pt> mkPoints(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                int cluster = Math.floorMod(i, 8);
                double bx = Math.floorMod(cluster, 4) * 10.0;
                double by = (cluster / 4) * 10.0;
                double jx = (Math.floorMod(i * 37 + 11, 29) - 14) * 0.25;
                double jy = (Math.floorMod(i * 53 + 7, 29) - 14) * 0.25;
                return new Pt(bx + jx, by + jy);
            })
            .toList();
    }

    private static int nearest(Pt p, List<Pt> centroids) {
        int bestC = 0;
        double bestD = 1.0e18;
        int k = centroids.size();
        for (int c = 0; c < k; c++) {
            Pt m = centroids.get(c);
            double dx = p.x() - m.x();
            double dy = p.y() - m.y();
            double d = dx * dx + dy * dy;
            if (d < bestD) {
                bestD = d;
                bestC = c;
            }
        }
        return bestC;
    }

    private static List<Pt> step(List<Pt> centroids, List<Pt> pts, int n) {
        List<Integer> assignments = IntStream.range(0, n)
            .mapToObj(i -> nearest(pts.get(i), centroids))
            .toList();
        return IntStream.range(0, centroids.size())
            .mapToObj(c -> {
                double sx = 0.0;
                double sy = 0.0;
                int cnt = 0;
                for (int i = 0; i < n; i++) {
                    if (assignments.get(i) == c) {
                        Pt p = pts.get(i);
                        sx += p.x();
                        sy += p.y();
                        cnt++;
                    }
                }
                if (cnt > 0) {
                    double inv = 1.0 / cnt;
                    return new Pt(sx * inv, sy * inv);
                }
                return centroids.get(c);
            })
            .toList();
    }

    private static int run(List<Pt> pts, int count) {
        int n = Math.min(Math.max(0, count), pts.size());
        int k = 8;
        List<Pt> centroids = IntStream.range(0, k)
            .mapToObj(i -> {
                int idx = i * 19;
                return idx < n ? pts.get(idx) : ZERO_PT;
            })
            .toList();
        for (int it = 0; it < 15; it++) {
            centroids = step(centroids, pts, n);
        }
        double s = 0.0;
        for (int c = 0; c < k; c++) {
            Pt m = centroids.get(c);
            s += m.x() * (c + 1.0) + m.y() * 2.0;
        }
        long floored = (long) Math.floor(s * 100.0);
        return (int) Math.floorMod(floored + MOD, MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Pt> pts = mkPoints(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(pts, count);
        };
    }
}
