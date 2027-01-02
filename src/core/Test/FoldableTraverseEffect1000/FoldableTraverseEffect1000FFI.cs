// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.FoldableTraverseEffect1000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Select((v, i) => (1 + (i % 2)) * v).Aggregate(0, (t, x) => unchecked(t + x));

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            int[] xs = count == input.Length ? input : input.Take(count).ToArray();
            int acc = 0;
            int[] prefix = xs.Select(x => { acc = unchecked(acc + x); return acc; }).ToArray();
            return WeightedChecksum(prefix);
        };
    }
}
