// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.NumberFromStringLoop1000FFI;

public static class FFI
{
    private static double? ParseNum(string s)
    {
        if (string.IsNullOrWhiteSpace(s)) return null;
        return double.TryParse(s, NumberStyles.Float, CultureInfo.InvariantCulture, out double v) && double.IsFinite(v) ? v : null;
    }

    public static Func<object, object> MakeAction(int size)
    {
        string[] samples = Enumerable.Range(0, size).Select(i => (i % 4) switch
        {
            0 => (i % 97).ToString(CultureInfo.InvariantCulture) + ".25",
            1 => "-" + ((i % 53) + 1).ToString(CultureInfo.InvariantCulture) + ".5",
            2 => ((i % 9) + 1).ToString(CultureInfo.InvariantCulture) + ".5e2",
            _ => "badnum" + i.ToString(CultureInfo.InvariantCulture),
        }).ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            string[] xs = count == samples.Length ? samples : samples.Take(count).ToArray();
            double total = xs.Aggregate(0.0, (acc, s) => acc + (ParseNum(s) ?? -1.0));
            return (int)Math.Floor(total * 100.0);
        };
    }
}
