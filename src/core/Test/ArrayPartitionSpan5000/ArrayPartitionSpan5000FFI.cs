// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ArrayPartitionSpan5000FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = Enumerable.Range(0, size).Select(i => (i * 41 + 7) % 5000).ToArray();
        return countObj =>
        {
            _ = (int)countObj;
            var yes = new List<int>();
            var no = new List<int>();
            foreach (int x in xs)
            {
                if (x % 3 == 0) yes.Add(x);
                else no.Add(x);
            }
            int[] indexed = yes.Select((x, i) => (x + i * 2) % 1000003).ToArray();
            int split = 0;
            while (split < no.Count && no[split] < 4500) split++;
            int[] rev = no.Take(split).Reverse().ToArray();
            int s1 = indexed.Aggregate(0, (a, b) => (a + b) % 1000003);
            int s2 = rev.Aggregate(0, (a, b) => (a + b) % 1000003);
            return (s1 + s2 + (no.Count - split)) % 1000003;
        };
    }
}
