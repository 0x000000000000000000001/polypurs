// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.StringReplaceAll1kFFI;

public static class FFI
{
    private static int Checksum(string s) =>
        s.Aggregate(0, (t, c) => unchecked(t + c));

    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Concat(Enumerable.Repeat("abc_foo_12", size));
        return countObj =>
        {
            _ = (int)countObj;
            return Checksum(input.Replace("foo", "barbaz", StringComparison.Ordinal));
        };
    }
}
