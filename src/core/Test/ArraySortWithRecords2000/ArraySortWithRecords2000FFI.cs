// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.ArraySortWithRecords2000FFI;

public static class FFI
{
    private sealed record Item(int Id, int Score, string Tag);

    public static Func<object, object> MakeAction(int size)
    {
        Item[] items = Enumerable.Range(0, size)
            .Select(i => new Item(i, (i * 97 + 31) % 503, "item_" + (i % 17).ToString(CultureInfo.InvariantCulture)))
            .ToArray();

        return countObj =>
        {
            _ = (int)countObj;
            Item[] sorted = items.OrderBy(r => r.Score).ToArray();
            int acc = 0;
            for (int i = 0; i < sorted.Length; i++)
            {
                Item r = sorted[i];
                acc = (acc + (i + 1) * (r.Score + 1) + r.Id) % 1000003;
            }
            return acc;
        };
    }
}
