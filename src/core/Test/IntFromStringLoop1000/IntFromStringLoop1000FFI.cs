// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.IntFromStringLoop1000FFI;

public static class FFI
{
    private static int? ParseStrictInt(string s)
    {
        if (s.Length == 0 || s[0] == '+' || char.IsWhiteSpace(s[0]) || char.IsWhiteSpace(s[s.Length - 1]))
        {
            return null;
        }
        return int.TryParse(s, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out int v) ? v : null;
    }

    public static Func<object, object> MakeAction(int size)
    {
        string[] samples = Enumerable.Range(0, size).Select(i => (i % 4) switch
        {
            0 => (i * 13 + 7).ToString(CultureInfo.InvariantCulture),
            1 => (-(i * 7 + 3)).ToString(CultureInfo.InvariantCulture),
            2 => "notanint" + i.ToString(CultureInfo.InvariantCulture),
            _ => (i * 5 + 11).ToString(CultureInfo.InvariantCulture),
        }).ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            string[] xs = count == samples.Length ? samples : samples.Take(count).ToArray();
            return xs.Aggregate(0, (acc, s) => unchecked(acc + (ParseStrictInt(s) ?? -1)));
        };
    }
}
