using System;

namespace Test.NumNBody50FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;
    private const int BodyCount = 24;

    private struct Body
    {
        public double X;
        public double Y;
        public double Z;
        public double Vx;
        public double Vy;
        public double Vz;
        public double Mass;
    }

    public static Func<object, object> MakeAction(int size)
    {
        Body[] initial = new Body[BodyCount];
        for (int i = 0; i < BodyCount; i++)
        {
            double fi = i + 1;
            initial[i] = new Body
            {
                X = Math.Sin(fi * 0.7) * 2.5,
                Y = Math.Cos(fi * 1.1) * 2.5,
                Z = Math.Sin(fi * 1.7) * 1.2,
                Vx = Math.Cos(fi * 0.5) * 0.2,
                Vy = Math.Sin(fi * 0.9) * 0.2,
                Vz = Math.Cos(fi * 1.3) * 0.1,
                Mass = 0.5 + (i % 5) * 0.25
            };
        }

        return countObj =>
        {
            int count = (int)countObj;
            int steps = count < 0 ? 0 : count;
            Span<Body> b = stackalloc Body[BodyCount];
            initial.AsSpan().CopyTo(b);
            const double dt = 0.01;

            for (int s = 0; s < steps; s++)
            {
                for (int i = 0; i < BodyCount; i++)
                {
                    ref Body bi = ref b[i];
                    double xi = bi.X;
                    double yi = bi.Y;
                    double zi = bi.Z;
                    double mi = bi.Mass;
                    double vxi = bi.Vx;
                    double vyi = bi.Vy;
                    double vzi = bi.Vz;
                    for (int j = i + 1; j < BodyCount; j++)
                    {
                        ref Body bj = ref b[j];
                        double dx = xi - bj.X;
                        double dy = yi - bj.Y;
                        double dz = zi - bj.Z;
                        double d2 = dx * dx + dy * dy + dz * dz + 0.01;
                        double inv = 1.0 / Math.Sqrt(d2);
                        double mag = dt * inv * inv * inv;
                        double mj = bj.Mass;
                        vxi -= dx * mj * mag;
                        vyi -= dy * mj * mag;
                        vzi -= dz * mj * mag;
                        bj.Vx += dx * mi * mag;
                        bj.Vy += dy * mi * mag;
                        bj.Vz += dz * mi * mag;
                    }
                    bi.Vx = vxi;
                    bi.Vy = vyi;
                    bi.Vz = vzi;
                }
                for (int i = 0; i < BodyCount; i++)
                {
                    ref Body bi = ref b[i];
                    bi.X += dt * bi.Vx;
                    bi.Y += dt * bi.Vy;
                    bi.Z += dt * bi.Vz;
                }
            }

            double e = 0.0;
            for (int i = 0; i < BodyCount; i++)
            {
                Body bi = b[i];
                double ke = 0.5 * bi.Mass * (bi.Vx * bi.Vx + bi.Vy * bi.Vy + bi.Vz * bi.Vz);
                double pos = Math.Abs(bi.X) + Math.Abs(bi.Y) + Math.Abs(bi.Z);
                e += ke + pos * 0.01;
            }
            int val = (int)Math.Floor(e * 1000.0);
            int r = val % ModVal;
            return r < 0 ? r + ModVal : r;
        };
    }
}
