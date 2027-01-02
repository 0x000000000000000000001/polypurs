// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;

namespace Test.MapStringKeys1000FFI;

public static class FFI
{
    private sealed record Pair(string K, int V);

    public static Func<object, object> MakeAction(int _size)
    {
        Pair[] pa = Enumerable.Range(0, 500)
            .Select(i => new Pair("key_" + ((i * 37) % 500).ToString(CultureInfo.InvariantCulture), i + 1))
            .ToArray();
        Pair[] pb = Enumerable.Range(0, 500)
            .Select(i => new Pair("key_" + (250 + ((i * 41) % 500)).ToString(CultureInfo.InvariantCulture), i * 2 + 3))
            .ToArray();
        string[] qs = Enumerable.Range(0, 1000)
            .Select(i => "key_" + ((i * 53) % 800).ToString(CultureInfo.InvariantCulture))
            .ToArray();

        return countObj =>
        {
            _ = (int)countObj;
            var ma = new Dictionary<string, int>(500, StringComparer.Ordinal);
            foreach (Pair p in pa)
            {
                ma[p.K] = ma.TryGetValue(p.K, out int cur) ? cur + p.V : p.V;
            }
            var mb = new Dictionary<string, int>(500, StringComparer.Ordinal);
            foreach (Pair p in pb)
            {
                mb[p.K] = mb.TryGetValue(p.K, out int cur) ? cur + p.V : p.V;
            }
            var merged = new Dictionary<string, int>(ma, StringComparer.Ordinal);
            foreach (var kv in mb)
            {
                merged[kv.Key] = merged.TryGetValue(kv.Key, out int cur) ? cur + kv.Value : kv.Value;
            }
            var filtered = new Dictionary<string, int>(merged.Count, StringComparer.Ordinal);
            foreach (var kv in merged)
            {
                if (kv.Key.Length >= 5 && (kv.Value & 1) == 1)
                {
                    filtered[kv.Key] = kv.Value;
                }
            }
            int hitSum = qs.Aggregate(0, (acc, k) => filtered.TryGetValue(k, out int v) ? acc + v : acc);
            int foldSum = filtered.Aggregate(0, (acc, kv) => (acc + kv.Key.Length + kv.Value) % 1000003);
            return (hitSum + foldSum) % 1000003;
        };
    }
}
