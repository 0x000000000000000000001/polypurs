using System;
using System.Collections.Generic;
using System.Runtime.InteropServices;

namespace Test.MapUnionWithAsymmetric2000FFICheatcode;

public static class FFI
{
    private readonly struct Entry
    {
        public readonly string Key;
        public readonly int Value;

        public Entry(string key, int value)
        {
            Key = key;
            Value = value;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        var deltas = new Entry[size][];
        for (int i = 0; i < size; i++)
        {
            string k1 = "sym_" + ((i * 11 + 3) % 503);
            int v1 = (i % 17) + 1;
            string k2 = "sym_" + ((i * 7 + 1) % 503);
            int v2 = (i % 13) + 1;
            deltas[i] = k1 == k2
                ? new[] { new Entry(k2, v2) }
                : new[] { new Entry(k1, v1), new Entry(k2, v2) };
        }

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < deltas.Length ? count : deltas.Length;
            var merged = new Dictionary<string, int>(512, StringComparer.Ordinal);
            for (int i = 0; i < k; i++)
            {
                var arr = deltas[i];
                for (int j = 0; j < arr.Length; j++)
                {
                    ref int val = ref CollectionsMarshal.GetValueRefOrAddDefault(merged, arr[j].Key, out _);
                    val += arr[j].Value;
                }
            }
            int total = 0;
            foreach (int v in merged.Values)
            {
                total = (total + v) % 1000000007;
            }
            return total + merged.Count;
        };
    }
}
