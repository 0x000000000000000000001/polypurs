using System;
using System.Collections.Generic;

namespace Test.ForeignObjectFromFoldable1000FFICheatcode;

public static class FFI
{
    private readonly struct Pair
    {
        public readonly string Key;
        public readonly int Value;

        public Pair(string key, int value)
        {
            Key = key;
            Value = value;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        Pair[] pairs = new Pair[size];
        for (int i = 0; i < size; i++) pairs[i] = new Pair("k" + i, i + 1);
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, pairs.Length);
            var dict = new Dictionary<string, int>(n, StringComparer.Ordinal);
            for (int i = 0; i < n; i++) dict[pairs[i].Key] = pairs[i].Value;
            int total = dict.Count;
            foreach (int value in dict.Values) total += value;
            return total;
        };
    }
}
