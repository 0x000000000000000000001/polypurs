using System;
using System.Runtime.CompilerServices;

namespace Test.NumDotProduct5000FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static double DotAndNorm(double[] a, double[] b, int len)
    {
        double dot = 0.0;
        double sx = 0.0;
        double sy = 0.0;
        for (int i = 0; i < len; i++)
        {
            double ai = a[i];
            double bi = b[i];
            dot += ai * bi;
            sx += ai * ai;
            sy += bi * bi;
        }
        return dot / (Math.Sqrt(sx) * Math.Sqrt(sy) + 1.0) + dot * 0.001;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static double TaxedSum(double rate, double[] a, int len)
    {
        double acc = 0.0;
        for (int i = 0; i < len; i++)
        {
            acc += a[i] * rate + 0.25;
        }
        return acc;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        double[] xs = new double[n0];
        double[] ys = new double[n0];
        for (int i = 0; i < n0; i++)
        {
            xs[i] = ((i * 17 + 3) % 97) * 0.125 + 0.5;
            ys[i] = ((i * 31 + 7) % 89) * 0.125 + 0.25;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > xs.Length ? xs.Length : count);
            double r1 = DotAndNorm(xs, ys, k);
            double r2 = DotAndNorm(ys, xs, k);
            double r3 = TaxedSum(1.07, xs, k) + TaxedSum(1.13, ys, k);
            int val = (int)Math.Floor((r1 + r2 + r3 * 0.01) * 100.0);
            int r = val % ModVal;
            return r < 0 ? r + ModVal : r;
        };
    }
}
