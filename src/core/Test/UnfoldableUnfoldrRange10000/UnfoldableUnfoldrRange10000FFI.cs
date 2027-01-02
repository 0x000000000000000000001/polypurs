// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.UnfoldableUnfoldrRange10000FFI;

public static class FFI
{
    private static int WeightedChecksum(int[] values) =>
        values.Select((v, i) => (1 + (i % 2)) * v).Aggregate(0, (t, x) => unchecked(t + x));

    private static T[] Unfoldr<T, TSeed>(Func<TSeed, (T Value, TSeed Next)?> f, TSeed seed)
    {
        var list = new List<T>();
        TSeed s = seed;
        while (f(s) is (T value, TSeed next))
        {
            list.Add(value);
            s = next;
        }
        return list.ToArray();
    }

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int[] arr = Unfoldr<int, int>(i => i > count ? null : (i, i + 1), 1);
            return WeightedChecksum(arr);
        };
    }
}
