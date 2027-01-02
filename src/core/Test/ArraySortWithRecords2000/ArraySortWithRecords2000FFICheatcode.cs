// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;

namespace Test.ArraySortWithRecords2000FFICheatcode;

public static class FFI
{
    private readonly struct Item
    {
        public readonly int Id;
        public readonly int Score;
        public readonly string Tag;

        public Item(int id, int score, string tag)
        {
            Id = id;
            Score = score;
            Tag = tag;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        Item[] items = new Item[size];
        for (int i = 0; i < size; i++)
        {
            items[i] = new Item(i, (i * 97 + 31) % 503, "item_" + (i % 17).ToString(CultureInfo.InvariantCulture));
        }

        return countObj =>
        {
            int count = (int)countObj;
            Item[] outArr = new Item[count];
            Array.Copy(items, outArr, count);
            Array.Sort(outArr, static (a, b) =>
            {
                int cmp = a.Score.CompareTo(b.Score);
                return cmp != 0 ? cmp : a.Id.CompareTo(b.Id);
            });
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                acc = (acc + (i + 1) * (outArr[i].Score + 1) + outArr[i].Id) % 1000003;
            }
            return acc;
        };
    }
}
