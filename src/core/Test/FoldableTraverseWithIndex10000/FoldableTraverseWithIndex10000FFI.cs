// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.FoldableTraverseWithIndex10000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Select((v, i) => (1 + (i % 2)) * v).Aggregate(0, (t, x) => unchecked(t + x));

    private static int[] TraverseWithIndexMaybe(Func<int, int, int?> f, int[] xs)
    {
        var outList = new List<int>(xs.Length);
        for (int i = 0; i < xs.Length; i++)
        {
            int? v = f(i, xs[i]);
            if (!v.HasValue) return null;
            outList.Add(v.Value);
        }
        return outList.ToArray();
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            int[] xs = count == input.Length ? input : input.Take(count).ToArray();
            int[] res = TraverseWithIndexMaybe((i, x) => x > 0 ? x + (i % 7) : null, xs);
            return res is null ? -1 : WeightedChecksum(res);
        };
    }
}
