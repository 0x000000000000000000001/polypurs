// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Text;

namespace Test.TypeclassGeneric2000FFICheatcode;

public static class FFI
{
    private readonly struct GVal
    {
        public readonly int Tag;
        public readonly int A;
        public readonly bool B;
        public readonly string S;
        public readonly int C;

        public GVal(int tag, int a, bool b, string s, int c)
        {
            Tag = tag;
            A = a;
            B = b;
            S = s;
            C = c;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        GVal[] xs = new GVal[size];
        for (int i = 0; i < size; i++)
        {
            int t = i % 6;
            if (t == 0) xs[i] = new GVal(0, 0, false, "", 0);
            else if (t == 1) xs[i] = new GVal(1, 0, (i & 1) == 0, "", 0);
            else if (t == 2) xs[i] = new GVal(2, i * 7, false, "", 0);
            else if (t == 3) xs[i] = new GVal(3, 0, false, "str_" + (i % 31).ToString(CultureInfo.InvariantCulture), 0);
            else if (t == 4) xs[i] = new GVal(4, i, false, "p_" + (i % 19).ToString(CultureInfo.InvariantCulture), 0);
            else xs[i] = new GVal(5, i, false, "n_" + (i % 23).ToString(CultureInfo.InvariantCulture), i * 3);
        }

        return countObj =>
        {
            int count = (int)countObj;
            var sb = new StringBuilder(48);
            int acc = 0;
            for (int i = 0; i + 1 < count; i++)
            {
                GVal x = xs[i];
                GVal y = xs[i + 1];
                int c = x.Tag - y.Tag;
                if (c == 0)
                {
                    if (x.Tag == 1) c = (x.B ? 1 : 0) - (y.B ? 1 : 0);
                    else if (x.Tag == 2) c = x.A.CompareTo(y.A);
                    else if (x.Tag == 3) c = string.CompareOrdinal(x.S, y.S);
                    else if (x.Tag == 4) c = x.A != y.A ? x.A.CompareTo(y.A) : string.CompareOrdinal(x.S, y.S);
                    else if (x.Tag == 5)
                    {
                        c = x.A != y.A ? x.A.CompareTo(y.A)
                            : !string.Equals(x.S, y.S, StringComparison.Ordinal) ? string.CompareOrdinal(x.S, y.S)
                            : x.C.CompareTo(y.C);
                    }
                }
                int eqBit = c == 0 ? 1 : 0;
                int cmpBit = c < 0 ? 2 : c == 0 ? 3 : 5;
                int showLen = 0;
                if ((i & 3) == 0)
                {
                    sb.Clear();
                    if (x.Tag == 0) sb.Append("GNull");
                    else if (x.Tag == 1) { sb.Append("(GBool "); sb.Append(x.B ? "true" : "false"); sb.Append(')'); }
                    else if (x.Tag == 2) { sb.Append("(GInt "); sb.Append(x.A.ToString(CultureInfo.InvariantCulture)); sb.Append(')'); }
                    else if (x.Tag == 3) { sb.Append("(GStr \""); sb.Append(x.S); sb.Append("\")"); }
                    else if (x.Tag == 4) { sb.Append("(GPair "); sb.Append(x.A.ToString(CultureInfo.InvariantCulture)); sb.Append(" \""); sb.Append(x.S); sb.Append("\")"); }
                    else { sb.Append("(GNode "); sb.Append(x.A.ToString(CultureInfo.InvariantCulture)); sb.Append(" \""); sb.Append(x.S); sb.Append("\" "); sb.Append(x.C.ToString(CultureInfo.InvariantCulture)); sb.Append(')'); }
                    showLen = sb.Length;
                }
                acc = (acc + eqBit + cmpBit + showLen) % 1000003;
            }
            return acc;
        };
    }
}
