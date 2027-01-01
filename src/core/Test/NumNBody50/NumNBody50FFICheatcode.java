package ffi.Test.NumNBody50;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class NumNBody50FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;
    private static final int BODY_COUNT = 24;

    private NumNBody50FFICheatcodeFfi() {}

    private static final class BodyFixture {
        final double[] x;
        final double[] y;
        final double[] z;
        final double[] vx;
        final double[] vy;
        final double[] vz;
        final double[] mass;

        BodyFixture(
            double[] x,
            double[] y,
            double[] z,
            double[] vx,
            double[] vy,
            double[] vz,
            double[] mass
        ) {
            this.x = x;
            this.y = y;
            this.z = z;
            this.vx = vx;
            this.vy = vy;
            this.vz = vz;
            this.mass = mass;
        }
    }

    private static BodyFixture mkBodies() {
        double[] x = new double[BODY_COUNT];
        double[] y = new double[BODY_COUNT];
        double[] z = new double[BODY_COUNT];
        double[] vx = new double[BODY_COUNT];
        double[] vy = new double[BODY_COUNT];
        double[] vz = new double[BODY_COUNT];
        double[] mass = new double[BODY_COUNT];
        for (int i = 0; i < BODY_COUNT; i++) {
            double fi = i + 1.0;
            x[i] = Math.sin(fi * 0.7) * 2.5;
            y[i] = Math.cos(fi * 1.1) * 2.5;
            z[i] = Math.sin(fi * 1.7) * 1.2;
            vx[i] = Math.cos(fi * 0.5) * 0.2;
            vy[i] = Math.sin(fi * 0.9) * 0.2;
            vz[i] = Math.cos(fi * 1.3) * 0.1;
            mass[i] = 0.5 + (i % 5) * 0.25;
        }
        return new BodyFixture(x, y, z, vx, vy, vz, mass);
    }

    private static int run(BodyFixture init, int count) {
        int steps = Math.max(0, count);
        double[] x = init.x.clone();
        double[] y = init.y.clone();
        double[] z = init.z.clone();
        double[] vx = init.vx.clone();
        double[] vy = init.vy.clone();
        double[] vz = init.vz.clone();
        double[] mass = init.mass;
        double dt = 0.01;

        for (int s = 0; s < steps; s++) {
            for (int i = 0; i < BODY_COUNT; i++) {
                double xi = x[i];
                double yi = y[i];
                double zi = z[i];
                double vxi = vx[i];
                double vyi = vy[i];
                double vzi = vz[i];
                double mi = mass[i];
                for (int j = i + 1; j < BODY_COUNT; j++) {
                    double dx = xi - x[j];
                    double dy = yi - y[j];
                    double dz = zi - z[j];
                    double d2 = dx * dx + dy * dy + dz * dz + 0.01;
                    double inv = 1.0 / Math.sqrt(d2);
                    double mag = dt * inv * inv * inv;
                    double mj = mass[j];
                    vxi -= dx * mj * mag;
                    vyi -= dy * mj * mag;
                    vzi -= dz * mj * mag;
                    vx[j] += dx * mi * mag;
                    vy[j] += dy * mi * mag;
                    vz[j] += dz * mi * mag;
                }
                vx[i] = vxi;
                vy[i] = vyi;
                vz[i] = vzi;
            }
            for (int i = 0; i < BODY_COUNT; i++) {
                x[i] += dt * vx[i];
                y[i] += dt * vy[i];
                z[i] += dt * vz[i];
            }
        }

        double e = 0.0;
        for (int i = 0; i < BODY_COUNT; i++) {
            double ke = 0.5 * mass[i] * (vx[i] * vx[i] + vy[i] * vy[i] + vz[i] * vz[i]);
            double pos = Math.abs(x[i]) + Math.abs(y[i]) + Math.abs(z[i]);
            e += ke + pos * 0.01;
        }
        return (int) Math.floorMod((long) Math.floor(e * 1000.0), MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final BodyFixture fixture = mkBodies();
        return countObj -> {
            int count = (Integer) countObj;
            return run(fixture, count);
        };
    }
}
