using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ForeignObjectUnion1000FFI;

public static class FFI
{
    private static Dictionary<string, int> Union(
        Dictionary<string, int> left,
        Dictionary<string, int> right)
    {
        var merged = new Dictionary<string, int>(left.Count + right.Count, StringComparer.Ordinal);
        foreach (KeyValuePair<string, int> kv in right) merged[kv.Key] = kv.Value;
        foreach (KeyValuePair<string, int> kv in left) merged[kv.Key] = kv.Value;
        return merged;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int half = size / 2;
        Dictionary<string, int> left = Enumerable.Range(0, size)
            .ToDictionary(i => "k" + i, i => i + 1, StringComparer.Ordinal);
        Dictionary<string, int> right = Enumerable.Range(0, size)
            .ToDictionary(i => "k" + (i + half), i => i + 10001, StringComparer.Ordinal);
        return _ =>
        {
            Dictionary<string, int> merged = Union(left, right);
            return merged.Aggregate(merged.Count, (acc, kv) => acc + kv.Value);
        };
    }
}
