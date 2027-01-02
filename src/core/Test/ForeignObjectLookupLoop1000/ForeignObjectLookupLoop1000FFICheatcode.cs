using System;
using System.Collections.Generic;

namespace Test.ForeignObjectLookupLoop1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        var obj = new Dictionary<string, int>(size, StringComparer.Ordinal);
        string[] queries = new string[size];
        for (int i = 0; i < size; i++)
        {
            obj["k" + i] = i + 1;
            queries[i] = ((i & 1) == 0 ? "k" : "m") + i;
        }
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, queries.Length);
            int acc = 0;
            for (int i = 0; i < n; i++)
            {
                if (obj.TryGetValue(queries[i], out int value)) acc += value;
            }
            return acc;
        };
    }
}
