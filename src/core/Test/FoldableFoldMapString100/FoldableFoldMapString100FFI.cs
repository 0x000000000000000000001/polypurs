// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.FoldableFoldMapString100FFI;

public static class FFI
{
    private static int Checksum(string s) =>
        s.Aggregate(0, (t, c) => unchecked(t + c));

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            int[] xs = count == input.Length ? input : input.Take(count).ToArray();
            string joined = xs.Aggregate("", (acc, x) => acc + x.ToString(CultureInfo.InvariantCulture) + ",");
            return Checksum(joined);
        };
    }
}
