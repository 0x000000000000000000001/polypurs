// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.EnumFromTo10000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Select((v, i) => (1 + (i % 2)) * v).Aggregate(0, (t, x) => unchecked(t + x));

    private static int[] EnumFromTo(int lo, int hi) =>
        lo > hi ? Array.Empty<int>() : Enumerable.Range(lo, hi - lo + 1).ToArray();

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            return WeightedChecksum(EnumFromTo(1, count));
        };
    }
}
