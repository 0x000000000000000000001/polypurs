using System;

namespace Test.DpMatrixChain40FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;

    private static int[] BuildDims(int n)
    {
        int[] dims = new int[n + 1];
        for (int i = 0; i <= n; i++)
        {
            dims[i] = 5 + (i * 17 + 11) % 43;
        }
        return dims;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int len = size > 0 ? size : 0;
        int[] dims = BuildDims(len);

        return countObj =>
        {
            int count = (int)countObj;
            int maxN = dims.Length > 0 ? dims.Length - 1 : 0;
            int n = count < 0 ? 0 : (count < maxN ? count : maxN);
            if (n <= 1) return 0;

            int[] dp = new int[n * n];
            for (int cl = 2; cl <= n; cl++)
            {
                int maxI = n - cl;
                for (int i = 0; i <= maxI; i++)
                {
                    int j = i + cl - 1;
                    int best = 1000000000;
                    int di = dims[i];
                    int dj1 = dims[j + 1];
                    int rowI = i * n;
                    for (int k = i; k < j; k++)
                    {
                        int cost = dp[rowI + k] + dp[(k + 1) * n + j] + di * dims[k + 1] * dj1;
                        if (cost < best) best = cost;
                    }
                    dp[rowI + j] = best;
                }
            }
            return dp[n - 1] % Mod;
        };
    }
}
