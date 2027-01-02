// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.SetOps1000FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] asArr = Enumerable.Range(0, size).Select(i => (i * 37 + 11) % 1500).ToArray();
        int[] bsArr = Enumerable.Range(0, size).Select(i => 500 + ((i * 43 + 7) % 1500)).ToArray();
        int[] qsArr = Enumerable.Range(0, size).Select(i => (i * 29) % 2200).ToArray();

        return countObj =>
        {
            _ = (int)countObj;
            var sa = new HashSet<int>(asArr);
            var sb = new HashSet<int>(bsArr);
            var su = new HashSet<int>(sa);
            su.UnionWith(sb);
            var si = new HashSet<int>();
            var sd = new HashSet<int>();
            foreach (int x in sa)
            {
                if (sb.Contains(x)) si.Add(x);
                else sd.Add(x);
            }
            int hits = qsArr.Count(x => su.Contains(x));
            int s1 = si.Aggregate(0, (acc, x) => (acc + x) % 1000003);
            int s2 = sd.Aggregate(0, (acc, x) => (acc + x) % 1000003);
            return (hits * 13 + s1 + s2 + su.Count) % 1000003;
        };
    }
}
