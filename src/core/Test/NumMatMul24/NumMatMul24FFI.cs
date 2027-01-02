using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.NumMatMul24FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        int total0 = n0 * n0;
        var a = Enumerable.Range(0, total0)
            .Select(i => Mod(i * 13 + 5, 23) * 0.25)
            .ToImmutableArray();
        var b = Enumerable.Range(0, total0)
            .Select(i => Mod(i * 19 + 7, 29) * 0.25)
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > n0 ? n0 : count);
            if (a.Length < n * n || b.Length < n * n) return 0;

            var c = Enumerable.Range(0, n)
                .SelectMany(i => Enumerable.Range(0, n)
                    .Select(j => Enumerable.Range(0, n)
                        .Aggregate(0.0, (acc, k) => acc + a[i * n + k] * b[k * n + j])))
                .ToImmutableArray();
            double s = c.Aggregate(0.0, (acc, v) => acc + v);
            return Mod((int)Math.Floor(s * 10.0), ModVal);
        };
    }
}
