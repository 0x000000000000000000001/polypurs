using System;

namespace Test.PerceusDeriv6FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private abstract record Expr;
    private sealed record Val(int Value) : Expr;
    private sealed record Var(int Name) : Expr;
    private sealed record Add(Expr Left, Expr Right) : Expr;
    private sealed record Mul(Expr Left, Expr Right) : Expr;
    private sealed record Pow(Expr Base, Expr Exp) : Expr;
    private sealed record Ln(Expr Arg) : Expr;

    private static readonly Expr Val0 = new Val(0);
    private static readonly Expr Val1 = new Val(1);
    private static readonly Expr ValNeg1 = new Val(-1);

    private static int PsMod(int a)
    {
        int r = a % Mod;
        return r < 0 ? r + Mod : r;
    }

    private static int Pown(int a, int n)
    {
        static int Go(int baseVal, int k, int acc) =>
            k <= 0 ? acc : Go(baseVal, k - 1, PsMod(unchecked(acc * baseVal)));
        return Go(a, n, 1);
    }

    private static Expr AddE(Expr a, Expr b)
    {
        if (a is Val va && b is Val vb)
        {
            return new Val(PsMod(unchecked(va.Value + vb.Value)));
        }
        if (a is Val { Value: 0 }) return b;
        if (b is Val { Value: 0 }) return a;
        if (b is Val) return AddE(b, a);
        if (a is Val va2 && b is Add(Val vm, Expr f))
        {
            return AddE(new Val(PsMod(unchecked(va2.Value + vm.Value))), f);
        }
        if (b is Add(Val vn, Expr g))
        {
            return AddE(vn, AddE(a, g));
        }
        if (a is Add(Expr f2, Expr g2))
        {
            return AddE(f2, AddE(g2, b));
        }
        return new Add(a, b);
    }

    private static Expr MulE(Expr a, Expr b)
    {
        if (a is Val va && b is Val vb)
        {
            return new Val(PsMod(unchecked(va.Value * vb.Value)));
        }
        if (a is Val { Value: 0 } || b is Val { Value: 0 }) return Val0;
        if (a is Val { Value: 1 }) return b;
        if (b is Val { Value: 1 }) return a;
        if (b is Val) return MulE(b, a);
        if (a is Val va2 && b is Mul(Val vm, Expr f))
        {
            return MulE(new Val(PsMod(unchecked(va2.Value * vm.Value))), f);
        }
        if (b is Mul(Val vn, Expr g))
        {
            return MulE(vn, MulE(a, g));
        }
        if (a is Mul(Expr f2, Expr g2))
        {
            return MulE(f2, MulE(g2, b));
        }
        return new Mul(a, b);
    }

    private static Expr PowE(Expr a, Expr b)
    {
        if (a is Val vm && b is Val vn) return new Val(Pown(vm.Value, vn.Value));
        if (b is Val { Value: 0 }) return Val1;
        if (b is Val { Value: 1 }) return a;
        if (a is Val { Value: 0 }) return Val0;
        return new Pow(a, b);
    }

    private static Expr LnE(Expr f) =>
        f is Val { Value: 1 } ? Val0 : new Ln(f);

    private static Expr Deriv(int x, Expr e) => e switch
    {
        Val => Val0,
        Var v => v.Name == x ? Val1 : Val0,
        Add(Expr f, Expr g) => AddE(Deriv(x, f), Deriv(x, g)),
        Mul(Expr f, Expr g) => AddE(MulE(f, Deriv(x, g)), MulE(g, Deriv(x, f))),
        Pow(Expr f, Expr g) => MulE(
            PowE(f, g),
            AddE(
                MulE(MulE(g, Deriv(x, f)), PowE(f, ValNeg1)),
                MulE(LnE(f), Deriv(x, g)))),
        Ln(Expr f) => MulE(Deriv(x, f), PowE(f, ValNeg1)),
        _ => Val0
    };

    private static int CountNodes(Expr e) => e switch
    {
        Val => 1,
        Var => 1,
        Add(Expr f, Expr g) => 1 + CountNodes(f) + CountNodes(g),
        Mul(Expr f, Expr g) => 1 + CountNodes(f) + CountNodes(g),
        Pow(Expr f, Expr g) => 1 + CountNodes(f) + CountNodes(g),
        Ln(Expr f) => 1 + CountNodes(f),
        _ => 0
    };

    private static int Nest(int i, Expr e, int acc)
    {
        if (i <= 0) return acc;
        Expr eNext = Deriv(1, e);
        int c = CountNodes(eNext);
        return Nest(i - 1, eNext, PsMod(unchecked(acc * 31 + c)));
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            Expr init = new Pow(new Var(1), new Var(1));
            return Nest(count, init, 0);
        };
    }
}
