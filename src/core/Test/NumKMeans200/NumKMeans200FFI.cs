using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.NumKMeans200FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private readonly record struct Pt(double X, double Y);

    private static readonly Pt ZeroPt = new Pt(0.0, 0.0);

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static int Nearest(Pt p, ImmutableArray<Pt> centroids) =>
        Enumerable.Range(0, centroids.Length)
            .Aggregate(
                (BestC: 0, BestD: 1.0e18),
                (best, c) =>
                {
                    Pt m = centroids[c];
                    double dx = p.X - m.X;
                    double dy = p.Y - m.Y;
                    double d = dx * dx + dy * dy;
                    return d < best.BestD ? (c, d) : best;
                })
            .BestC;

    private static ImmutableArray<Pt> Step(ImmutableArray<Pt> centroids, ImmutableArray<Pt> pts, int n)
    {
        var assignments = Enumerable.Range(0, n)
            .Select(i => Nearest(pts[i], centroids))
            .ToImmutableArray();
        return Enumerable.Range(0, centroids.Length)
            .Select(c =>
            {
                var (sx, sy, cnt) = Enumerable.Range(0, n).Aggregate(
                    (Sx: 0.0, Sy: 0.0, Cnt: 0),
                    (acc, i) => assignments[i] == c
                        ? (acc.Sx + pts[i].X, acc.Sy + pts[i].Y, acc.Cnt + 1)
                        : acc);
                if (cnt > 0)
                {
                    double inv = 1.0 / cnt;
                    return new Pt(sx * inv, sy * inv);
                }
                return centroids[c];
            })
            .ToImmutableArray();
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        var pts = Enumerable.Range(0, n0)
            .Select(i =>
            {
                int cluster = Mod(i, 8);
                double bx = Mod(cluster, 4) * 10.0;
                double by = (cluster / 4) * 10.0;
                double jx = (Mod(i * 37 + 11, 29) - 14) * 0.25;
                double jy = (Mod(i * 53 + 7, 29) - 14) * 0.25;
                return new Pt(bx + jx, by + jy);
            })
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > pts.Length ? pts.Length : count);
            const int k = 8;
            var initCentroids = Enumerable.Range(0, k)
                .Select(i => i * 19 < n ? pts[i * 19] : ZeroPt)
                .ToImmutableArray();
            var finalCentroids = Enumerable.Range(0, 15)
                .Aggregate(initCentroids, (cs, _) => Step(cs, pts, n));
            double s = Enumerable.Range(0, k)
                .Aggregate(0.0, (acc, c) => acc + finalCentroids[c].X * (c + 1) + finalCentroids[c].Y * 2.0);
            return Mod((int)Math.Floor(s * 100.0) + ModVal, ModVal);
        };
    }
}
