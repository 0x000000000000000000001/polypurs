// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.StringFromCodePointArray1kFFI;

public static class FFI
{
    private static int Checksum(string s) =>
        s.EnumerateRunes().Aggregate(0, (t, r) => unchecked(t + r.Value));

    public static Func<object, object> MakeAction(int size)
    {
        string sample = string.Concat(Enumerable.Repeat("a\U0001F600\u00E9", size)) + "z";
        int[] cps = sample.EnumerateRunes().Select(r => r.Value).ToArray();
        return countObj =>
        {
            _ = (int)countObj;
            string rebuilt = string.Concat(cps.Select(char.ConvertFromUtf32));
            return Checksum(rebuilt);
        };
    }
}
