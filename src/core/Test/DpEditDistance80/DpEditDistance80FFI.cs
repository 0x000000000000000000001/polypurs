using System;
using System.Linq;

namespace Test.DpEditDistance80FFI;

public static class FFI
{
    private static int[] MkCodes(int seed, int len) =>
        Enumerable.Range(0, len).Select(i => 97 + (i * seed + 7) % 13).ToArray();

    private static int[] NextRow(int i, int ca, int[] b, int k, int[] prev)
    {
        int[] row = new int[k + 1];
        row[0] = i;
        int left = i;
        for (int idx = 0; idx < k; idx++)
        {
            int cb = b[idx];
            int diag = prev[idx];
            int up = prev[idx + 1];
            int cost = ca == cb ? diag : 1 + Math.Min(diag, Math.Min(up, left));
            row[idx + 1] = cost;
            left = cost;
        }
        return row;
    }

    private static int EditDistance(int[] a, int[] b, int k)
    {
        int[] initRow = Enumerable.Range(0, k + 1).ToArray();
        int[] finalRow = Enumerable.Range(0, k).Aggregate(
            initRow,
            (prev, idx) => NextRow(idx + 1, a[idx], b, k, prev));
        return finalRow[k];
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
            int d1 = EditDistance(a, b, k);
            int d2 = EditDistance(b, c, k);
            int d3 = EditDistance(a, c, k);
            return d1 * 10000 + d2 * 100 + d3;
        };
    }
}
