using System;
using System.Collections.Generic;

namespace Test.ForeignObjectMapFilter1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        var obj = new Dictionary<string, int>(size, StringComparer.Ordinal);
        for (int i = 0; i < size; i++) obj["k" + i] = i + 1;
        return _ =>
        {
            var result = new Dictionary<string, int>(obj.Count / 2, StringComparer.Ordinal);
            foreach (KeyValuePair<string, int> kv in obj)
            {
                int mapped = kv.Value * 3 + 1;
                if ((mapped & 1) == 0) result[kv.Key] = mapped;
            }
            int total = result.Count;
            foreach (int value in result.Values) total += value;
            return total;
        };
    }
}
