using System;

namespace Test.PerceusCFold12FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private abstract record Expr;
    private sealed record Var(int Id) : Expr;
    private sealed record Val(int Value) : Expr;
    private sealed record Add(Expr Left, Expr Right) : Expr;
    private sealed record Mul(Expr Left, Expr Right) : Expr;

    private static readonly Expr Var1 = new Var(1);

    private static int PsMod(int a)
    {
        int r = a % Mod;
        return r < 0 ? r + Mod : r;
    }

    private static Expr MkExpr(int n, int v)
    {
        if (n <= 0)
        {
            return v == 0 ? Var1 : new Val(v);
        }
        return new Add(MkExpr(n - 1, v + 1), MkExpr(n - 1, v > 1 ? v - 1 : 0));
    }

    private static Expr AppendAdd(Expr e1, Expr e2) => e1 switch
    {
        Add(Expr a, Expr b) => new Add(a, AppendAdd(b, e2)),
        _ => new Add(e1, e2)
    };

    private static Expr AppendMul(Expr e1, Expr e2) => e1 switch
    {
        Mul(Expr a, Expr b) => new Mul(a, AppendMul(b, e2)),
        _ => new Mul(e1, e2)
    };

    private static Expr Reassoc(Expr e) => e switch
    {
        Add(Expr e1, Expr e2) => AppendAdd(Reassoc(e1), Reassoc(e2)),
        Mul(Expr e1, Expr e2) => AppendMul(Reassoc(e1), Reassoc(e2)),
        _ => e
    };

    private static Expr ConstFolding(Expr e)
    {
        switch (e)
        {
            case Add(Expr e1, Expr e2):
            {
                Expr a = ConstFolding(e1);
                Expr b = ConstFolding(e2);
                if (a is Val va)
                {
                    if (b is Val vb)
                    {
                        return new Val(PsMod(unchecked(va.Value + vb.Value)));
                    }
                    if (b is Add(Expr bl, Val vbr))
                    {
                        return new Add(new Val(PsMod(unchecked(va.Value + vbr.Value))), bl);
                    }
                    if (b is Add(Val vbl, Expr br))
                    {
                        return new Add(new Val(PsMod(unchecked(va.Value + vbl.Value))), br);
                    }
                }
                return new Add(a, b);
            }
            case Mul(Expr e1, Expr e2):
            {
                Expr a = ConstFolding(e1);
                Expr b = ConstFolding(e2);
                if (a is Val va)
                {
                    if (b is Val vb)
                    {
                        return new Val(PsMod(unchecked(va.Value * vb.Value)));
                    }
                    if (b is Mul(Expr bl, Val vbr))
                    {
                        return new Mul(new Val(PsMod(unchecked(va.Value * vbr.Value))), bl);
                    }
                    if (b is Mul(Val vbl, Expr br))
                    {
                        return new Mul(new Val(PsMod(unchecked(va.Value * vbl.Value))), br);
                    }
                }
                return new Mul(a, b);
            }
            default:
                return e;
        }
    }

    private static int Eval(Expr e) => e switch
    {
        Var => 0,
        Val v => v.Value,
        Add(Expr l, Expr r) => PsMod(unchecked(Eval(l) + Eval(r))),
        Mul(Expr l, Expr r) => PsMod(unchecked(Eval(l) * Eval(r))),
        _ => 0
    };

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n < 0) n = 0;
            Expr e = MkExpr(n, 1);
            int v1 = Eval(e);
            Expr folded = ConstFolding(Reassoc(e));
            int v2 = Eval(folded);
            return PsMod(unchecked(v1 * 3 + v2));
        };
    }
}
