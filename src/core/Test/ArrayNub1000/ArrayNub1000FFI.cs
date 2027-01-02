// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ArrayNub1000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Select((v, i) => (1 + (i % 2)) * v).Aggregate(0, (t, x) => unchecked(t + x));

    private static int[] Nub(int[] xs)
    {
        var indexed = xs.Select((v, i) => (Index: i, Value: v))
            .OrderBy(p => p.Value)
            .ThenBy(p => p.Index)
            .ToArray();
        var dedup = new List<(int Index, int Value)>();
        for (int i = 0; i < indexed.Length; i++)
        {
            if (i == 0 || indexed[i].Value != indexed[i - 1].Value)
            {
                dedup.Add(indexed[i]);
            }
        }
        return dedup.OrderBy(p => p.Index).Select(p => p.Value).ToArray();
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(0, size).Select(i => (i * 37 + 13) % 251).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            int[] xs = count == input.Length ? input : input.Take(count).ToArray();
            return WeightedChecksum(Nub(xs));
        };
    }
}
