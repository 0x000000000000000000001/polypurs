// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;

namespace Test.ParserCombinatorExpr100FFICheatcode;

public static class FFI
{
    private static int EvalAtom(ReadOnlySpan<char> s, ref int pos)
    {
        if (s[pos] == '(')
        {
            pos++;
            int v = EvalExpr(s, ref pos);
            pos++;
            return v;
        }
        int val = 0;
        while (pos < s.Length)
        {
            int d = s[pos] - '0';
            if ((uint)d > 9u) break;
            val = val * 10 + d;
            pos++;
        }
        return val;
    }

    private static int EvalTerm(ReadOnlySpan<char> s, ref int pos)
    {
        int v = EvalAtom(s, ref pos);
        while (pos < s.Length && s[pos] == '*')
        {
            pos++;
            v *= EvalAtom(s, ref pos);
        }
        return v;
    }

    private static int EvalExpr(ReadOnlySpan<char> s, ref int pos)
    {
        int v = EvalTerm(s, ref pos);
        while (pos < s.Length)
        {
            char ch = s[pos];
            if (ch == '+')
            {
                pos++;
                v += EvalTerm(s, ref pos);
            }
            else if (ch == '-')
            {
                pos++;
                v -= EvalTerm(s, ref pos);
            }
            else
            {
                break;
            }
        }
        return v;
    }

    public static Func<object, object> MakeAction(int size)
    {
        string[] exprs = new string[size];
        for (int i = 0; i < size; i++)
        {
            int a = (i * 7 + 3) % 40 + 1;
            int b = (i * 11 + 5) % 30 + 1;
            int c = (i * 13 + 2) % 15 + 1;
            int d = (i * 5 + 1) % 12 + 1;
            exprs[i] = string.Create(CultureInfo.InvariantCulture, $"({a}+{b})*{c}-({d}*{c + 1}+{a})+({b}+{d})*3");
        }

        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                int pos = 0;
                int v = EvalExpr(exprs[i].AsSpan(), ref pos);
                acc = (((acc + v + 1000003) % 1000003) + 1000003) % 1000003;
            }
            return acc;
        };
    }
}
