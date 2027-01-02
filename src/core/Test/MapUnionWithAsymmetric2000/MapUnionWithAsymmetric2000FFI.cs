using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.MapUnionWithAsymmetric2000FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        var deltas = Enumerable.Range(0, size).Select(i =>
        {
            string k1 = "sym_" + ((i * 11 + 3) % 503);
            int v1 = (i % 17) + 1;
            string k2 = "sym_" + ((i * 7 + 1) % 503);
            int v2 = (i % 13) + 1;
            var small = new SortedDictionary<string, int>(StringComparer.Ordinal);
            small[k1] = v1;
            small[k2] = v2;
            return small;
        }).ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < deltas.Length ? count : deltas.Length;
            var merged = deltas.Take(k).Aggregate(
                new SortedDictionary<string, int>(StringComparer.Ordinal),
                (acc, small) =>
                {
                    foreach (var kv in small)
                    {
                        acc[kv.Key] = acc.TryGetValue(kv.Key, out int cur) ? cur + kv.Value : kv.Value;
                    }
                    return acc;
                });
            int total = merged.Values.Aggregate(0, (acc, v) => (acc + v) % 1000000007);
            return total + merged.Count;
        };
    }
}
