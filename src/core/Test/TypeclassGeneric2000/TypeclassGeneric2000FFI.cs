// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.TypeclassGeneric2000FFI;

public static class FFI
{
    private abstract record GVal(int Tag);
    private sealed record GNull() : GVal(0);
    private sealed record GBool(bool B) : GVal(1);
    private sealed record GInt(int A) : GVal(2);
    private sealed record GStr(string S) : GVal(3);
    private sealed record GPair(int A, string S) : GVal(4);
    private sealed record GNode(int A, string S, int C) : GVal(5);

    private static GVal MkVal(int i) => (i % 6) switch
    {
        0 => new GNull(),
        1 => new GBool(i % 2 == 0),
        2 => new GInt(i * 7),
        3 => new GStr("str_" + (i % 31).ToString(CultureInfo.InvariantCulture)),
        4 => new GPair(i, "p_" + (i % 19).ToString(CultureInfo.InvariantCulture)),
        _ => new GNode(i, "n_" + (i % 23).ToString(CultureInfo.InvariantCulture), i * 3),
    };

    private static int CmpVal(GVal x, GVal y)
    {
        if (x.Tag != y.Tag) return x.Tag < y.Tag ? -1 : 1;
        return (x, y) switch
        {
            (GNull, GNull) => 0,
            (GBool a, GBool b) => a.B == b.B ? 0 : (a.B ? 1 : -1),
            (GInt a, GInt b) => a.A.CompareTo(b.A),
            (GStr a, GStr b) => Math.Sign(string.CompareOrdinal(a.S, b.S)),
            (GPair a, GPair b) => a.A != b.A ? a.A.CompareTo(b.A) : Math.Sign(string.CompareOrdinal(a.S, b.S)),
            (GNode a, GNode b) => a.A != b.A ? a.A.CompareTo(b.A)
                : !string.Equals(a.S, b.S, StringComparison.Ordinal) ? Math.Sign(string.CompareOrdinal(a.S, b.S))
                : a.C.CompareTo(b.C),
            _ => 0,
        };
    }

    private static string ShowVal(GVal x) => x switch
    {
        GNull => "GNull",
        GBool b => "(GBool " + (b.B ? "true" : "false") + ")",
        GInt n => "(GInt " + n.A.ToString(CultureInfo.InvariantCulture) + ")",
        GStr s => "(GStr \"" + s.S + "\")",
        GPair p => "(GPair " + p.A.ToString(CultureInfo.InvariantCulture) + " \"" + p.S + "\")",
        GNode nd => "(GNode " + nd.A.ToString(CultureInfo.InvariantCulture) + " \"" + nd.S + "\" " + nd.C.ToString(CultureInfo.InvariantCulture) + ")",
        _ => "",
    };

    public static Func<object, object> MakeAction(int size)
    {
        GVal[] xs = Enumerable.Range(0, size).Select(MkVal).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 0; i + 1 < count; i++)
            {
                GVal a = xs[i];
                GVal b = xs[i + 1];
                int c = CmpVal(a, b);
                int eqBit = c == 0 ? 1 : 0;
                int cmpBit = c < 0 ? 2 : c == 0 ? 3 : 5;
                int showLen = i % 4 == 0 ? ShowVal(a).Length : 0;
                acc = (acc + eqBit + cmpBit + showLen) % 1000003;
            }
            return acc;
        };
    }
}
