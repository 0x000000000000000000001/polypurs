using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ForeignObjectFromFoldable1000FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        (string Key, int Value)[] pairs = Enumerable.Range(0, size)
            .Select(i => ("k" + i, i + 1))
            .ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, pairs.Length);
            Dictionary<string, int> dict = pairs
                .Take(n)
                .ToDictionary(p => p.Key, p => p.Value, StringComparer.Ordinal);
            return dict.Aggregate(dict.Count, (acc, kv) => acc + kv.Value);
        };
    }
}
