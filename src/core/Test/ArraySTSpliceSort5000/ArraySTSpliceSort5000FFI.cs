// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ArraySTSpliceSort5000FFI;

public static class FFI
{
    private static void Splice(List<int> list, int start, int deleteCount, params int[] items)
    {
        int len = list.Count;
        int actualStart = start < 0 ? Math.Max(len + start, 0) : Math.Min(start, len);
        int actualDelete = Math.Clamp(deleteCount, 0, len - actualStart);
        if (actualDelete > 0) list.RemoveRange(actualStart, actualDelete);
        if (items.Length > 0) list.InsertRange(actualStart, items);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = Enumerable.Range(0, size).Select(i => (i * 79 + 17) % 5000).ToArray();
        return countObj =>
        {
            _ = (int)countObj;
            var st = new List<int>(xs);
            for (int i = 0; i < 50; i++)
            {
                int idx = i * 50;
                Splice(st, idx, 2, idx + 1, idx + 2, idx + 3);
            }
            Splice(st, -5, 2, 999, 998);
            Splice(st, 999999, 5, 777);
            for (int i = 0; i < 500; i++)
            {
                st[i * 7] = (i * 53 + 11) % 1000;
            }
            st.Add(42);
            st.Sort();
            return st.Aggregate(0, (acc, x) => (acc * 3 + x) % 1000003);
        };
    }
}
