using System;
using System.Linq;

namespace Test.ArrayZipUnzip10000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Aggregate(
            (Index: 0, Total: 0),
            (acc, value) => (acc.Index + 1, acc.Total + (1 + (acc.Index & 1)) * value),
            acc => acc.Total);

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = Enumerable.Range(1, size).ToArray();
        int[] ys = xs.Select(x => (x % 500) + 1).ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, xs.Length);
            (int Fst, int Snd)[] zipped = xs.Take(n).Zip(ys.Take(n), (a, b) => (a, b)).ToArray();
            int[] left = zipped.Select(p => p.Fst).ToArray();
            int[] right = zipped.Select(p => p.Snd).ToArray();
            return WeightedChecksum(left) + WeightedChecksum(right);
        };
    }
}
