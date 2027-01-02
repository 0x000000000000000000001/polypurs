using System;
using System.Linq;

namespace Test.ArrayFilter10000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Aggregate(
            (Index: 0, Total: 0),
            (acc, value) => (acc.Index + 1, acc.Total + (1 + (acc.Index & 1)) * value),
            acc => acc.Total);

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            int[] filtered = input.Take(n).Where(value => value % 2 == 0).ToArray();
            return WeightedChecksum(filtered);
        };
    }
}
