// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.RecordMergeShow1000FFI;

public static class FFI
{
    private sealed record LeftRec(int A, string B, bool C);
    private sealed record RightRec(int D, string E, int F);
    private sealed record MergedRec(int A, string B, bool C, int D, string E, int F);

    private static string ShowRec(MergedRec r) =>
        "{ a: " + r.A.ToString(CultureInfo.InvariantCulture) +
        ", b: \"" + r.B +
        "\", c: " + (r.C ? "true" : "false") +
        ", d: " + r.D.ToString(CultureInfo.InvariantCulture) +
        ", e: \"" + r.E +
        "\", f: " + r.F.ToString(CultureInfo.InvariantCulture) + " }";

    public static Func<object, object> MakeAction(int _size)
    {
        var l = new LeftRec(1, "hello", true);
        var r = new RightRec(42, "world", 7);
        return countObj =>
        {
            int count = (int)countObj;
            return Enumerable.Range(0, count).Aggregate(0, (acc, i) =>
            {
                var merged = new MergedRec(l.A + i, l.B, l.C, r.D, r.E, r.F + i);
                return unchecked(acc + ShowRec(merged).Length);
            });
        };
    }
}
