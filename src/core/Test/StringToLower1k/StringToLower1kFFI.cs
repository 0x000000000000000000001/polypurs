// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.StringToLower1kFFI;

public static class FFI
{
    private static int Checksum(string s) =>
        s.Aggregate(0, (t, c) => unchecked(t + c));

    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Concat(Enumerable.Repeat("HelloWorld_PureScript2026 ", size));
        return countObj =>
        {
            _ = (int)countObj;
            return Checksum(input.ToLowerInvariant());
        };
    }
}
