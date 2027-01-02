// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ListSortGroupBy2000FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = Enumerable.Range(0, size).Select(i => ((i + 1) * 73 + 19) % 199).ToArray();
        return countObj =>
        {
            _ = (int)countObj;
            int[] sorted = xs.OrderBy(v => v).ToArray();
            var groups = new List<List<int>>();
            foreach (int v in sorted)
            {
                if (groups.Count > 0 && groups[groups.Count - 1][0] == v)
                {
                    groups[groups.Count - 1].Add(v);
                }
                else
                {
                    groups.Add(new List<int> { v });
                }
            }
            return groups.Aggregate(0, (acc, g) => (acc * 31 + g[0] * g.Count) % 1000003);
        };
    }
}
