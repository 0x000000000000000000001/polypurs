using System;
using System.Linq;

namespace Test.ArraySortDescending10000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Aggregate(
            (Index: 0, Total: 0),
            (acc, value) => (acc.Index + 1, acc.Total + (1 + (acc.Index & 1)) * value),
            acc => acc.Total);

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(0, size).Select(i => size - i).ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            int[] sorted = input.Take(n).OrderBy(value => value).ToArray();
            return WeightedChecksum(sorted);
        };
    }
}
