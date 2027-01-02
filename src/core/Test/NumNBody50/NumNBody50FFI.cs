using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.NumNBody50FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private readonly record struct Body(
        double X,
        double Y,
        double Z,
        double Vx,
        double Vy,
        double Vz,
        double Mass);

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static ImmutableArray<Body> MkBodies(int n) =>
        Enumerable.Range(0, n)
            .Select(i =>
            {
                double fi = i + 1;
                return new Body(
                    Math.Sin(fi * 0.7) * 2.5,
                    Math.Cos(fi * 1.1) * 2.5,
                    Math.Sin(fi * 1.7) * 1.2,
                    Math.Cos(fi * 0.5) * 0.2,
                    Math.Sin(fi * 0.9) * 0.2,
                    Math.Cos(fi * 1.3) * 0.1,
                    0.5 + (i % 5) * 0.25);
            })
            .ToImmutableArray();

    private static ImmutableArray<Body> StepOnce(ImmutableArray<Body> bodies, double dt)
    {
        int n = bodies.Length;
        return Enumerable.Range(0, n)
            .Select(k =>
            {
                Body bk = bodies[k];
                var (vx1, vy1, vz1) = Enumerable.Range(0, k).Aggregate(
                    (Vx: bk.Vx, Vy: bk.Vy, Vz: bk.Vz),
                    (vel, i) =>
                    {
                        Body bi = bodies[i];
                        double dx = bi.X - bk.X;
                        double dy = bi.Y - bk.Y;
                        double dz = bi.Z - bk.Z;
                        double d2 = dx * dx + dy * dy + dz * dz + 0.01;
                        double inv = 1.0 / Math.Sqrt(d2);
                        double mag = dt * inv * inv * inv;
                        return (
                            vel.Vx + dx * bi.Mass * mag,
                            vel.Vy + dy * bi.Mass * mag,
                            vel.Vz + dz * bi.Mass * mag);
                    });
                var (vx2, vy2, vz2) = Enumerable.Range(k + 1, n - (k + 1)).Aggregate(
                    (Vx: vx1, Vy: vy1, Vz: vz1),
                    (vel, j) =>
                    {
                        Body bj = bodies[j];
                        double dx = bk.X - bj.X;
                        double dy = bk.Y - bj.Y;
                        double dz = bk.Z - bj.Z;
                        double d2 = dx * dx + dy * dy + dz * dz + 0.01;
                        double inv = 1.0 / Math.Sqrt(d2);
                        double mag = dt * inv * inv * inv;
                        return (
                            vel.Vx - dx * bj.Mass * mag,
                            vel.Vy - dy * bj.Mass * mag,
                            vel.Vz - dz * bj.Mass * mag);
                    });
                return new Body(
                    bk.X + dt * vx2,
                    bk.Y + dt * vy2,
                    bk.Z + dt * vz2,
                    vx2,
                    vy2,
                    vz2,
                    bk.Mass);
            })
            .ToImmutableArray();
    }

    private static double Energy(ImmutableArray<Body> bodies) =>
        bodies.Aggregate(0.0, (acc, b) =>
        {
            double ke = 0.5 * b.Mass * (b.Vx * b.Vx + b.Vy * b.Vy + b.Vz * b.Vz);
            double pos = Math.Abs(b.X) + Math.Abs(b.Y) + Math.Abs(b.Z);
            return acc + ke + pos * 0.01;
        });

    public static Func<object, object> MakeAction(int size)
    {
        ImmutableArray<Body> initial = MkBodies(24);

        return countObj =>
        {
            int count = (int)countObj;
            int steps = count < 0 ? 0 : count;
            var finalBodies = Enumerable.Range(0, steps)
                .Aggregate(initial, (bodies, _) => StepOnce(bodies, 0.01));
            double e = Energy(finalBodies);
            return Mod((int)Math.Floor(e * 1000.0), ModVal);
        };
    }
}
