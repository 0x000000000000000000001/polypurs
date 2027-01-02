// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Runtime.InteropServices;

namespace Test.MapCompositeKey1000FFICheatcode;

public static class FFI
{
    private readonly struct CompKey : IEquatable<CompKey>
    {
        public readonly int A;
        public readonly string B;

        public CompKey(int a, string b)
        {
            A = a;
            B = b;
        }

        public bool Equals(CompKey other) => A == other.A && string.Equals(B, other.B, StringComparison.Ordinal);

        public override bool Equals(object obj) => obj is CompKey other && Equals(other);

        public override int GetHashCode() => HashCode.Combine(A, StringComparer.Ordinal.GetHashCode(B));
    }

    public static Func<object, object> MakeAction(int size)
    {
        CompKey[] keys = new CompKey[size];
        for (int i = 0; i < size; i++)
        {
            keys[i] = new CompKey((i * 19) % 97, "tag_" + (i % 29).ToString(CultureInfo.InvariantCulture));
        }

        return countObj =>
        {
            int count = (int)countObj;
            var m = new Dictionary<CompKey, int>(count);
            for (int i = 0; i < count; i++)
            {
                CollectionsMarshal.GetValueRefOrAddDefault(m, keys[i], out _)++;
            }
            int delN = count < 200 ? count : 200;
            for (int i = 0; i < delN; i++)
            {
                CompKey k = keys[i];
                if (m.TryGetValue(k, out int v) && v % 3 == 0)
                {
                    m.Remove(k);
                }
            }
            int hitSum = 0;
            for (int i = 0; i < count; i++)
            {
                if (m.TryGetValue(keys[i], out int v))
                {
                    hitSum += v;
                }
            }
            int foldSum = 0;
            foreach (var kv in m)
            {
                foldSum = (foldSum + kv.Key.A * 7 + kv.Value) % 1000003;
            }
            return (hitSum + foldSum) % 1000003;
        };
    }
}
