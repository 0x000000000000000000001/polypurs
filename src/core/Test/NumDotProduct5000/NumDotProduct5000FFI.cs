using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Test.NumDotProduct5000FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private readonly record struct DotAcc(double Dot, double Sx, double Sy);

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static double DotAndNorm(IEnumerable<double> xs, IEnumerable<double> ys)
    {
        var acc = xs.Zip(ys).Aggregate(
            new DotAcc(0.0, 0.0, 0.0),
            (st, pair) => new DotAcc(
                st.Dot + pair.First * pair.Second,
                st.Sx + pair.First * pair.First,
                st.Sy + pair.Second * pair.Second));
        return acc.Dot / (Math.Sqrt(acc.Sx) * Math.Sqrt(acc.Sy) + 1.0) + acc.Dot * 0.001;
    }

    private static double TaxedSum(double rate, IEnumerable<double> xs) =>
        xs.Aggregate(0.0, (acc, a) => acc + a * rate + 0.25);

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        var xs = Enumerable.Range(0, n0)
            .Select(i => Mod(i * 17 + 3, 97) * 0.125 + 0.5)
            .ToImmutableArray();
        var ys = Enumerable.Range(0, n0)
            .Select(i => Mod(i * 31 + 7, 89) * 0.125 + 0.25)
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > xs.Length ? xs.Length : count);
            var a = xs.Take(k);
            var b = ys.Take(k);
            double r1 = DotAndNorm(a, b);
            double r2 = DotAndNorm(b, a);
            double r3 = TaxedSum(1.07, a) + TaxedSum(1.13, b);
            return Mod((int)Math.Floor((r1 + r2 + r3 * 0.01) * 100.0), ModVal);
        };
    }
}
