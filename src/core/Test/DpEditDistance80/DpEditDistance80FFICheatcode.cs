using System;

namespace Test.DpEditDistance80FFICheatcode;

public static class FFI
{
    private static int[] MkCodes(int seed, int len)
    {
        int[] outArr = new int[len];
        for (int i = 0; i < len; i++)
        {
            outArr[i] = 97 + (i * seed + 7) % 13;
        }
        return outArr;
    }

    private static int EditDist(int[] a, int[] b, int k)
    {
        Span<int> prev = k < 256 ? stackalloc int[k + 1] : new int[k + 1];
        Span<int> curr = k < 256 ? stackalloc int[k + 1] : new int[k + 1];
        for (int j = 0; j <= k; j++)
        {
            prev[j] = j;
        }
        for (int i = 1; i <= k; i++)
        {
            curr[0] = i;
            int ca = a[i - 1];
            for (int j = 1; j <= k; j++)
            {
                int diag = prev[j - 1];
                if (ca == b[j - 1])
                {
                    curr[j] = diag;
                }
                else
                {
                    int up = prev[j];
                    int left = curr[j - 1];
                    int mn = diag < up ? diag : up;
                    if (left < mn) mn = left;
                    curr[j] = 1 + mn;
                }
            }
            Span<int> tmp = prev;
            prev = curr;
            curr = tmp;
        }
        return prev[k];
    }

    public static Func<object, object> MakeAction(int size)
    {
        int len = size > 0 ? size : 0;
        int[] a = MkCodes(5, len);
        int[] b = MkCodes(9, len);
        int[] c = MkCodes(11, len);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < a.Length ? count : a.Length);
            int d1 = EditDist(a, b, k);
            int d2 = EditDist(b, c, k);
            int d3 = EditDist(a, c, k);
            return d1 * 10000 + d2 * 100 + d3;
        };
    }
}
