using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ForeignObjectMapFilter1000FFI;

public static class FFI
{
    private static Dictionary<string, int> MapValues(Func<int, int> f, Dictionary<string, int> source) =>
        source.ToDictionary(kv => kv.Key, kv => f(kv.Value), StringComparer.Ordinal);

    private static Dictionary<string, int> FilterValues(Func<int, bool> predicate, Dictionary<string, int> source) =>
        source.Where(kv => predicate(kv.Value)).ToDictionary(kv => kv.Key, kv => kv.Value, StringComparer.Ordinal);

    public static Func<object, object> MakeAction(int size)
    {
        Dictionary<string, int> obj = Enumerable.Range(0, size)
            .ToDictionary(i => "k" + i, i => i + 1, StringComparer.Ordinal);
        return _ =>
        {
            Dictionary<string, int> mapped = MapValues(v => v * 3 + 1, obj);
            Dictionary<string, int> filtered = FilterValues(v => v % 2 == 0, mapped);
            return filtered.Aggregate(filtered.Count, (acc, kv) => acc + kv.Value);
        };
    }
}
