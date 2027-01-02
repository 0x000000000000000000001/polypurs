using System;

namespace Test.PerceusQuicksortST4000FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;

    private static int[] BuildInput(int n)
    {
        int[] outArr = new int[n];
        int seed = 12345;
        for (int i = 0; i < n; i++)
        {
            seed = (seed * 11035 + 12345) % 65521;
            outArr[i] = seed;
        }
        return outArr;
    }

    private static void QSort(int[] a, int lo, int hi)
    {
        if (lo >= hi) return;
        int mid = (lo + hi) >> 1;
        int pivot = a[mid];
        a[mid] = a[hi];
        a[hi] = pivot;
        int i = lo;
        for (int j = lo; j < hi; j++)
        {
            int vj = a[j];
            if (vj <= pivot)
            {
                a[j] = a[i];
                a[i] = vj;
                i++;
            }
        }
        a[hi] = a[i];
        a[i] = pivot;
        QSort(a, lo, i - 1);
        QSort(a, i + 1, hi);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        int[] input = BuildInput(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < input.Length ? count : input.Length);
            int[] buf = new int[k];
            Array.Copy(input, buf, k);
            if (k > 1)
            {
                QSort(buf, 0, k - 1);
            }
            int acc = 0;
            for (int i = 0; i < k; i++)
            {
                acc = (acc * 31 + buf[i] + i) % Mod;
            }
            return acc;
        };
    }
}
