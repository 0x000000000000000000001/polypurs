using System;
using System.Linq;

namespace Test.DslExprEval500FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private abstract record Expr;
    private sealed record Lit(int Value) : Expr;
    private sealed record Var(string Name) : Expr;
    private sealed record Add(Expr Left, Expr Right) : Expr;
    private sealed record Sub(Expr Left, Expr Right) : Expr;
    private sealed record Mul(Expr Left, Expr Right) : Expr;
    private sealed record Let(string Name, Expr Rhs, Expr Body) : Expr;
    private sealed record IfPos(Expr Cond, Expr ThenBr, Expr ElseBr) : Expr;

    private abstract record EnvMap;
    private sealed record EmptyEnv : EnvMap;
    private sealed record NodeEnv(string Key, int Val, EnvMap Left, EnvMap Right) : EnvMap;

    private static readonly EnvMap Empty = new EmptyEnv();

    private static int PsMod(int a)
    {
        int r = a % Mod;
        return r < 0 ? r + Mod : r;
    }

    private static int EnvLookup(EnvMap env, string key)
    {
        while (env is NodeEnv n)
        {
            int cmp = string.CompareOrdinal(key, n.Key);
            if (cmp < 0) env = n.Left;
            else if (cmp > 0) env = n.Right;
            else return n.Val;
        }
        return 0;
    }

    private static EnvMap EnvInsert(EnvMap env, string key, int val)
    {
        if (env is NodeEnv n)
        {
            int cmp = string.CompareOrdinal(key, n.Key);
            if (cmp < 0) return new NodeEnv(n.Key, n.Val, EnvInsert(n.Left, key, val), n.Right);
            if (cmp > 0) return new NodeEnv(n.Key, n.Val, n.Left, EnvInsert(n.Right, key, val));
            return new NodeEnv(key, val, n.Left, n.Right);
        }
        return new NodeEnv(key, val, Empty, Empty);
    }

    private static int SkipWs(string s, int i)
    {
        while (i < s.Length && s[i] == ' ') i++;
        return i;
    }

    private static bool IsDigit(char c) => c >= '0' && c <= '9';
    private static bool IsAlpha(char c) => c >= 'a' && c <= 'z';

    private static (int Val, int Next) ParseNum(string s, int i, int acc)
    {
        if (i < s.Length && IsDigit(s[i]))
        {
            return ParseNum(s, i + 1, acc * 10 + (s[i] - '0'));
        }
        return (acc, i);
    }

    private static (string Name, int Next) ParseIdent(string s, int start, int i)
    {
        if (i < s.Length && (IsAlpha(s[i]) || IsDigit(s[i])))
        {
            return ParseIdent(s, start, i + 1);
        }
        return (s.Substring(start, i - start), i);
    }

    private static (Expr Expr, int Next) ParseExpr(string s, int i0)
    {
        int i = SkipWs(s, i0);
        if (i + 4 <= s.Length && s.AsSpan(i, 4).SequenceEqual("let "))
        {
            int nstart = SkipWs(s, i + 4);
            (string name, int i1) = ParseIdent(s, nstart, nstart);
            int iEq = SkipWs(s, i1);
            (Expr rhs, int i2) = ParseExpr(s, iEq + 1);
            int iIn = SkipWs(s, i2);
            (Expr body, int i3) = ParseExpr(s, iIn + 3);
            return (new Let(name, rhs, body), i3);
        }
        if (i + 3 <= s.Length && s.AsSpan(i, 3).SequenceEqual("if "))
        {
            (Expr cond, int i1) = ParseExpr(s, i + 3);
            int iQ = SkipWs(s, i1);
            (Expr tBr, int i2) = ParseExpr(s, iQ + 1);
            int iC = SkipWs(s, i2);
            (Expr fBr, int i3) = ParseExpr(s, iC + 1);
            return (new IfPos(cond, tBr, fBr), i3);
        }
        return ParseAdd(s, i);
    }

    private static (Expr Expr, int Next) ParseAdd(string s, int i0)
    {
        static (Expr, int) Go(string src, Expr acc, int i)
        {
            int j = SkipWs(src, i);
            if (j < src.Length && src[j] == '+')
            {
                (Expr rhs, int k) = ParseMul(src, j + 1);
                return Go(src, new Add(acc, rhs), k);
            }
            if (j < src.Length && src[j] == '-')
            {
                (Expr rhs, int k) = ParseMul(src, j + 1);
                return Go(src, new Sub(acc, rhs), k);
            }
            return (acc, j);
        }
        (Expr lhs, int i1) = ParseMul(s, i0);
        return Go(s, lhs, i1);
    }

    private static (Expr Expr, int Next) ParseMul(string s, int i0)
    {
        static (Expr, int) Go(string src, Expr acc, int i)
        {
            int j = SkipWs(src, i);
            if (j < src.Length && src[j] == '*')
            {
                (Expr rhs, int k) = ParseAtom(src, j + 1);
                return Go(src, new Mul(acc, rhs), k);
            }
            return (acc, j);
        }
        (Expr lhs, int i1) = ParseAtom(s, i0);
        return Go(s, lhs, i1);
    }

    private static (Expr Expr, int Next) ParseAtom(string s, int i0)
    {
        int i = SkipWs(s, i0);
        if (i >= s.Length)
        {
            return (new Lit(0), i);
        }
        char c = s[i];
        if (c == '(')
        {
            (Expr e, int i1) = ParseExpr(s, i + 1);
            int i2 = SkipWs(s, i1);
            return (e, i2 + 1);
        }
        if (IsDigit(c))
        {
            (int n, int i1) = ParseNum(s, i, 0);
            return (new Lit(n), i1);
        }
        if (IsAlpha(c))
        {
            (string name, int i1) = ParseIdent(s, i, i);
            return (new Var(name), i1);
        }
        return (new Lit(0), i);
    }

    private static int Eval(EnvMap env, Expr expr) => expr switch
    {
        Lit l => l.Value,
        Var v => EnvLookup(env, v.Name),
        Add(Expr a, Expr b) => PsMod(unchecked(Eval(env, a) + Eval(env, b))),
        Sub(Expr a, Expr b) => PsMod(unchecked(Eval(env, a) - Eval(env, b) + Mod)),
        Mul(Expr a, Expr b) => PsMod(unchecked(Eval(env, a) * Eval(env, b))),
        Let(string name, Expr rhs, Expr body) => Eval(EnvInsert(env, name, Eval(env, rhs)), body),
        IfPos(Expr c, Expr t, Expr f) => Eval(env, c) > 0 ? Eval(env, t) : Eval(env, f),
        _ => 0
    };

    private static string[] BuildPrograms(int n) =>
        Enumerable.Range(0, n).Select(i =>
        {
            int a = (i * 7 + 3) % 41 + 1;
            int b = (i * 11 + 5) % 29 + 1;
            int c = (i * 13 + 2) % 19 + 1;
            return $"let x = {a} * {b} + {c} in let y = x - {b} * 3 in if y ? (x + y) * {c} : x * 2 + {a}";
        }).ToArray();

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        string[] progs = BuildPrograms(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < progs.Length ? count : progs.Length);
            return progs.Take(k).Aggregate(0, (acc, src) =>
            {
                (Expr expr, _) = ParseExpr(src, 0);
                return PsMod(unchecked(acc * 31 + Eval(Empty, expr)));
            });
        };
    }
}
