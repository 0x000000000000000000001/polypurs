using System;
using System.Collections.Generic;

namespace Test.ForeignObjectUnion1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int half = size / 2;
        var left = new Dictionary<string, int>(size, StringComparer.Ordinal);
        var right = new Dictionary<string, int>(size, StringComparer.Ordinal);
        for (int i = 0; i < size; i++)
        {
            left["k" + i] = i + 1;
            right["k" + (i + half)] = i + 10001;
        }
        return _ =>
        {
            var merged = new Dictionary<string, int>(left.Count + right.Count, StringComparer.Ordinal);
            foreach (KeyValuePair<string, int> kv in right) merged[kv.Key] = kv.Value;
            foreach (KeyValuePair<string, int> kv in left) merged[kv.Key] = kv.Value;
            int total = merged.Count;
            foreach (int value in merged.Values) total += value;
            return total;
        };
    }
}
