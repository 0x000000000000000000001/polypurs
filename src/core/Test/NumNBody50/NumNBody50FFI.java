package ffi.Test.NumNBody50;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumNBody50FFIFfi {
    private static final long MOD = 1_000_003L;
    private static final int BODY_COUNT = 24;

    private NumNBody50FFIFfi() {}

    private record Body(
        double x,
        double y,
        double z,
        double vx,
        double vy,
        double vz,
        double mass
    ) {}

    private static List<Body> mkBodies(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                double fi = i + 1.0;
                return new Body(
                    Math.sin(fi * 0.7) * 2.5,
                    Math.cos(fi * 1.1) * 2.5,
                    Math.sin(fi * 1.7) * 1.2,
                    Math.cos(fi * 0.5) * 0.2,
                    Math.sin(fi * 0.9) * 0.2,
                    Math.cos(fi * 1.3) * 0.1,
                    0.5 + (i % 5) * 0.25
                );
            })
            .toList();
    }

    private static List<Body> stepOnce(List<Body> bodies, double dt) {
        int n = bodies.size();
        return IntStream.range(0, n)
            .mapToObj(k -> {
                Body bk = bodies.get(k);
                double vx = bk.vx();
                double vy = bk.vy();
                double vz = bk.vz();
                // Accumulate impulses from i < k first (matching pairOuter/pairInner order).
                for (int i = 0; i < k; i++) {
                    Body bi = bodies.get(i);
                    double dx = bi.x() - bk.x();
                    double dy = bi.y() - bk.y();
                    double dz = bi.z() - bk.z();
                    double d2 = dx * dx + dy * dy + dz * dz + 0.01;
                    double inv = 1.0 / Math.sqrt(d2);
                    double mag = dt * inv * inv * inv;
                    vx += dx * bi.mass() * mag;
                    vy += dy * bi.mass() * mag;
                    vz += dz * bi.mass() * mag;
                }
                // Then accumulate impulses from j > k.
                for (int j = k + 1; j < n; j++) {
                    Body bj = bodies.get(j);
                    double dx = bk.x() - bj.x();
                    double dy = bk.y() - bj.y();
                    double dz = bk.z() - bj.z();
                    double d2 = dx * dx + dy * dy + dz * dz + 0.01;
                    double inv = 1.0 / Math.sqrt(d2);
                    double mag = dt * inv * inv * inv;
                    vx -= dx * bj.mass() * mag;
                    vy -= dy * bj.mass() * mag;
                    vz -= dz * bj.mass() * mag;
                }
                return new Body(
                    bk.x() + dt * vx,
                    bk.y() + dt * vy,
                    bk.z() + dt * vz,
                    vx,
                    vy,
                    vz,
                    bk.mass()
                );
            })
            .toList();
    }

    private static double energy(List<Body> bodies) {
        double acc = 0.0;
        for (Body b : bodies) {
            double ke = 0.5 * b.mass() * (b.vx() * b.vx() + b.vy() * b.vy() + b.vz() * b.vz());
            double pos = Math.abs(b.x()) + Math.abs(b.y()) + Math.abs(b.z());
            acc += ke + pos * 0.01;
        }
        return acc;
    }

    private static int run(List<Body> initial, int count) {
        int steps = Math.max(0, count);
        List<Body> bodies = initial;
        for (int s = 0; s < steps; s++) {
            bodies = stepOnce(bodies, 0.01);
        }
        double e = energy(bodies);
        return (int) Math.floorMod((long) Math.floor(e * 1000.0), MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Body> initial = mkBodies(BODY_COUNT);
        return countObj -> {
            int count = (Integer) countObj;
            return run(initial, count);
        };
    }
}
