// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.StringSort100FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string[] words = Enumerable.Range(0, size)
            .Select(i => "word_" + ((i * 73 + 19) % 97).ToString(CultureInfo.InvariantCulture) + "_" + i.ToString(CultureInfo.InvariantCulture))
            .ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            string[] xs = words.Take(count).OrderBy(s => s, StringComparer.Ordinal).ToArray();
            return xs.Select((s, idx) => (1 + (idx % 3)) * (s.Length * 17 + s[5]))
                .Aggregate(0, (acc, v) => unchecked(acc + v));
        };
    }
}
