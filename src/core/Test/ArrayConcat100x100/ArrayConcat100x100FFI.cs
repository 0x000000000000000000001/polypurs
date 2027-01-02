using System;
using System.Linq;

namespace Test.ArrayConcat100x100FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Aggregate(
            (Index: 0, Total: 0),
            (acc, value) => (acc.Index + 1, acc.Total + (1 + (acc.Index & 1)) * value),
            acc => acc.Total);

    public static Func<object, object> MakeAction(int size)
    {
        int[][] chunks = Enumerable.Range(0, size)
            .Select(i => Enumerable.Range(i * 100 + 1, 100).ToArray())
            .ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, chunks.Length);
            int[] flat = chunks.Take(n).SelectMany(chunk => chunk).ToArray();
            return WeightedChecksum(flat);
        };
    }
}
