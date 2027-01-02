// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;

namespace Test.MapCompositeKey1000FFI;

public static class FFI
{
    private sealed record CompKey(int A, string B);

    public static Func<object, object> MakeAction(int size)
    {
        CompKey[] keys = Enumerable.Range(0, size)
            .Select(i => new CompKey((i * 19) % 97, "tag_" + (i % 29).ToString(CultureInfo.InvariantCulture)))
            .ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            CompKey[] slice = count == keys.Length ? keys : keys.Take(count).ToArray();
            var m = new Dictionary<CompKey, int>(slice.Length);
            foreach (CompKey k in slice)
            {
                m[k] = m.TryGetValue(k, out int cur) ? cur + 1 : 1;
            }
            int delN = Math.Min(200, slice.Length);
            for (int i = 0; i < delN; i++)
            {
                CompKey k = slice[i];
                if (m.TryGetValue(k, out int cur) && cur % 3 == 0)
                {
                    m.Remove(k);
                }
            }
            int hitSum = slice.Aggregate(0, (acc, k) => m.TryGetValue(k, out int v) ? acc + v : acc);
            int foldSum = m.Aggregate(0, (acc, kv) => (acc + kv.Key.A * 7 + kv.Value) % 1000003);
            return (hitSum + foldSum) % 1000003;
        };
    }
}
