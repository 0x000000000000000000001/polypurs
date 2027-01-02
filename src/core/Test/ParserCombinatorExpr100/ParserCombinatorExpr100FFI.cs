// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;

namespace Test.ParserCombinatorExpr100FFI;

public static class FFI
{
    private abstract record Expr;
    private sealed record Lit(int V) : Expr;
    private sealed record Add(Expr L, Expr R) : Expr;
    private sealed record Sub(Expr L, Expr R) : Expr;
    private sealed record Mul(Expr L, Expr R) : Expr;

    private sealed record ParseRes<T>(bool Ok, int Pos, T Val);

    private static int EvalExpr(Expr e) => e switch
    {
        Lit lit => lit.V,
        Add add => EvalExpr(add.L) + EvalExpr(add.R),
        Sub sub => EvalExpr(sub.L) - EvalExpr(sub.R),
        Mul mul => EvalExpr(mul.L) * EvalExpr(mul.R),
        _ => 0,
    };

    private static ParseRes<int> ParseNat(string s, int i)
    {
        int j = i;
        int v = 0;
        while (j < s.Length)
        {
            int c = s[j] - '0';
            if (c < 0 || c > 9) break;
            v = v * 10 + c;
            j++;
        }
        return j > i ? new ParseRes<int>(true, j, v) : new ParseRes<int>(false, i, 0);
    }

    private static ParseRes<Expr> ParseAtom(string s, int i)
    {
        if (i < s.Length && s[i] == '(')
        {
            ParseRes<Expr> r = ParseExpr(s, i + 1);
            if (r.Ok && r.Pos < s.Length && s[r.Pos] == ')')
            {
                return new ParseRes<Expr>(true, r.Pos + 1, r.Val);
            }
            return new ParseRes<Expr>(false, i, null);
        }
        ParseRes<int> n = ParseNat(s, i);
        return n.Ok ? new ParseRes<Expr>(true, n.Pos, new Lit(n.Val)) : new ParseRes<Expr>(false, i, null);
    }

    private static ParseRes<Expr> ParseTerm(string s, int i)
    {
        ParseRes<Expr> r = ParseAtom(s, i);
        if (!r.Ok) return r;
        while (r.Pos < s.Length && s[r.Pos] == '*')
        {
            ParseRes<Expr> rhs = ParseAtom(s, r.Pos + 1);
            if (!rhs.Ok) break;
            r = new ParseRes<Expr>(true, rhs.Pos, new Mul(r.Val, rhs.Val));
        }
        return r;
    }

    private static ParseRes<Expr> ParseExpr(string s, int i)
    {
        ParseRes<Expr> r = ParseTerm(s, i);
        if (!r.Ok) return r;
        while (r.Pos < s.Length)
        {
            char ch = s[r.Pos];
            if (ch != '+' && ch != '-') break;
            ParseRes<Expr> rhs = ParseTerm(s, r.Pos + 1);
            if (!rhs.Ok) break;
            Expr node = ch == '+' ? new Add(r.Val, rhs.Val) : new Sub(r.Val, rhs.Val);
            r = new ParseRes<Expr>(true, rhs.Pos, node);
        }
        return r;
    }

    public static Func<object, object> MakeAction(int size)
    {
        string[] exprs = Enumerable.Range(0, size).Select(i =>
        {
            int a = (i * 7 + 3) % 40 + 1;
            int b = (i * 11 + 5) % 30 + 1;
            int c = (i * 13 + 2) % 15 + 1;
            int d = (i * 5 + 1) % 12 + 1;
            return string.Create(CultureInfo.InvariantCulture, $"({a}+{b})*{c}-({d}*{c + 1}+{a})+({b}+{d})*3");
        }).ToArray();

        return countObj =>
        {
            _ = (int)countObj;
            return exprs.Aggregate(0, (acc, s) =>
            {
                ParseRes<Expr> r = ParseExpr(s, 0);
                return r.Ok ? (((acc + EvalExpr(r.Val) + 1000003) % 1000003) + 1000003) % 1000003 : acc - 1;
            });
        };
    }
}
