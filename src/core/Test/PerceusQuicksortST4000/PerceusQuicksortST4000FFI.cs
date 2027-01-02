using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.PerceusQuicksortST4000FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private static int[] BuildInput(int n)
    {
        int seed = 12345;
        return Enumerable.Range(0, n).Select(_ =>
        {
            seed = (seed * 11035 + 12345) % 65521;
            return seed;
        }).ToArray();
    }

    private static int[] QSortFP(int[] xs)
    {
        if (xs.Length <= 1)
        {
            return xs;
        }
        int pivot = xs[xs.Length / 2];
        var lt = new List<int>();
        var eq = new List<int>();
        var gt = new List<int>();
        for (int i = 0; i < xs.Length; i++)
        {
            int v = xs[i];
            if (v < pivot) lt.Add(v);
            else if (v > pivot) gt.Add(v);
            else eq.Add(v);
        }
        int[] left = QSortFP(lt.ToArray());
        int[] right = QSortFP(gt.ToArray());
        return left.Concat(eq).Concat(right).ToArray();
    }

    private static int Checksum(int[] xs) =>
        xs.Select((v, i) => (v, i)).Aggregate(0, (acc, p) => (acc * 31 + p.v + p.i) % Mod);

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        int[] input = BuildInput(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < input.Length ? count : input.Length);
            int[] slice = k == input.Length ? input : input.Take(k).ToArray();
            int[] sorted = QSortFP(slice);
            return Checksum(sorted);
        };
    }
}
