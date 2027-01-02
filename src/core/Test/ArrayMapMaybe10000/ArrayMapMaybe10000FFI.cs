using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ArrayMapMaybe10000FFI;

public static class FFI
{
    private static int[] MapMaybe(Func<int, int?> f, int[] values, int count)
    {
        var result = new List<int>();
        for (int i = 0; i < count; i++)
        {
            int? mapped = f(values[i]);
            if (mapped.HasValue) result.Add(mapped.Value);
        }
        return result.ToArray();
    }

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
            int[] mapped = MapMaybe(x => x % 3 == 0 ? (int?)null : x * 2 + 1, input, n);
            return WeightedChecksum(mapped);
        };
    }
}
