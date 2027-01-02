// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.NumberShowLoop1000FFI;

public static class FFI
{
    private static string ShowNum(double x)
    {
        string s = x.ToString("G", CultureInfo.InvariantCulture);
        return (s.IndexOf('.') < 0 && s.IndexOf('e') < 0 && s.IndexOf('E') < 0) ? s + ".0" : s;
    }

    public static Func<object, object> MakeAction(int size)
    {
        double[] nums = Enumerable.Range(0, size).Select(i => (i % 4) switch
        {
            0 => (i % 97) + 0.25,
            1 => -((i % 53) + 1 + 0.5),
            2 => (double)((i % 89) + 1),
            _ => (i % 41) + 0.75,
        }).ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            double[] xs = count == nums.Length ? nums : nums.Take(count).ToArray();
            return xs.Aggregate(0, (acc, x) => unchecked(acc + ShowNum(x).Length));
        };
    }
}
