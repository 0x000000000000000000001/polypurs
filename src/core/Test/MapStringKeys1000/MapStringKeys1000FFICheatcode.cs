// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Runtime.InteropServices;

namespace Test.MapStringKeys1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        string[] paK = new string[500];
        int[] paV = new int[500];
        string[] pbK = new string[500];
        int[] pbV = new int[500];
        string[] qs = new string[1000];
        for (int i = 0; i < 500; i++)
        {
            paK[i] = "key_" + ((i * 37) % 500).ToString(CultureInfo.InvariantCulture);
            paV[i] = i + 1;
            pbK[i] = "key_" + (250 + ((i * 41) % 500)).ToString(CultureInfo.InvariantCulture);
            pbV[i] = i * 2 + 3;
        }
        for (int i = 0; i < 1000; i++)
        {
            qs[i] = "key_" + ((i * 53) % 800).ToString(CultureInfo.InvariantCulture);
        }

        return countObj =>
        {
            _ = (int)countObj;
            var m = new Dictionary<string, int>(1000, StringComparer.Ordinal);
            for (int i = 0; i < 500; i++)
            {
                CollectionsMarshal.GetValueRefOrAddDefault(m, paK[i], out _) += paV[i];
            }
            for (int i = 0; i < 500; i++)
            {
                CollectionsMarshal.GetValueRefOrAddDefault(m, pbK[i], out _) += pbV[i];
            }
            int foldSum = 0;
            foreach (var kv in m)
            {
                if (kv.Key.Length >= 5 && (kv.Value & 1) == 1)
                {
                    foldSum = (foldSum + kv.Key.Length + kv.Value) % 1000003;
                }
                else
                {
                    m.Remove(kv.Key);
                }
            }
            int hitSum = 0;
            for (int i = 0; i < 1000; i++)
            {
                if (m.TryGetValue(qs[i], out int v))
                {
                    hitSum += v;
                }
            }
            return (hitSum + foldSum) % 1000003;
        };
    }
}
