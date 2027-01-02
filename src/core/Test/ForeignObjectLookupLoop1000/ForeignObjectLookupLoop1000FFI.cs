using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ForeignObjectLookupLoop1000FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        Dictionary<string, int> obj = Enumerable.Range(0, size)
            .ToDictionary(i => "k" + i, i => i + 1, StringComparer.Ordinal);
        string[] queries = Enumerable.Range(0, size)
            .Select(i => (i % 2 == 0 ? "k" : "m") + i)
            .ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, queries.Length);
            return queries
                .Take(n)
                .Aggregate(0, (acc, key) => obj.TryGetValue(key, out int value) ? acc + value : acc);
        };
    }
}
