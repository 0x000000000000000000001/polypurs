using System;

namespace Test.NumMatMul24FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        int total0 = n0 * n0;
        double[] a = new double[total0];
        double[] b = new double[total0];
        for (int i = 0; i < total0; i++)
        {
            a[i] = ((i * 13 + 5) % 23) * 0.25;
            b[i] = ((i * 19 + 7) % 29) * 0.25;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > n0 ? n0 : count);
            if (a.Length < n * n || b.Length < n * n) return 0;

            int total = n * n;
            double[] c = new double[total];
            for (int i = 0; i < n; i++)
            {
                int rowI = i * n;
                for (int k = 0; k < n; k++)
                {
                    double aik = a[rowI + k];
                    int rowK = k * n;
                    for (int j = 0; j < n; j++)
                    {
                        c[rowI + j] += aik * b[rowK + j];
                    }
                }
            }

            double s = 0.0;
            for (int i = 0; i < total; i++)
            {
                s += c[i];
            }
            int val = (int)Math.Floor(s * 10.0);
            int r = val % ModVal;
            return r < 0 ? r + ModVal : r;
        };
    }
}
