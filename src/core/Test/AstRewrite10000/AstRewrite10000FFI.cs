// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.AstRewrite10000FFI;

public static class FFI
{
    private abstract record Expr;
    private sealed record Lit(int V) : Expr;
    private sealed record Var(int V) : Expr;
    private sealed record Neg(Expr A) : Expr;
    private sealed record Add(Expr A, Expr B) : Expr;
    private sealed record Mul(Expr A, Expr B) : Expr;
    private sealed record IfExpr(Expr A, Expr B, Expr C) : Expr;

    private static Expr Build(int n, int seed)
    {
        if (n <= 1) return seed % 3 == 0 ? new Var(seed % 31) : new Lit(seed % 7);
        if (n == 2) return new Neg(Build(1, (seed + 1) % 100003));
        switch (seed % 4)
        {
            case 0:
            {
                int l = (n - 1) >> 1;
                return new Add(Build(l, (seed * 3 + 1) % 100003), Build(n - 1 - l, (seed * 5 + 2) % 100003));
            }
            case 1:
            {
                int l = (n - 1) >> 1;
                return new Mul(Build(l, (seed * 7 + 3) % 100003), Build(n - 1 - l, (seed * 11 + 4) % 100003));
            }
            case 2:
                return new Neg(Build(n - 1, (seed + 13) % 100003));
            default:
            {
                int a = (n - 1) / 3;
                int b = (n - 1 - a) >> 1;
                return new IfExpr(
                    Build(a, (seed + 1) % 100003),
                    Build(b, (seed + 2) % 100003),
                    Build(n - 1 - a - b, (seed + 3) % 100003));
            }
        }
    }

    private static Expr Rewrite(Expr e) => e switch
    {
        Lit lit => new Lit(lit.V),
        Var v => new Var(v.V + 1),
        Neg neg => Rewrite(neg.A) switch
        {
            Neg inner => inner.A,
            Lit lit => new Lit((10007 - lit.V) % 10007),
            var r => new Neg(r),
        },
        Add add => (Rewrite(add.A), Rewrite(add.B)) switch
        {
            (Lit l, Lit r) => new Lit((l.V + r.V) % 10007),
            (var l, Lit { V: 0 }) => l,
            (Lit { V: 0 }, var r) => r,
            (var l, var r) => new Add(l, r),
        },
        Mul mul => (Rewrite(mul.A), Rewrite(mul.B)) switch
        {
            (Lit l, Lit r) => new Lit((l.V * r.V) % 10007),
            (_, Lit { V: 0 }) or (Lit { V: 0 }, _) => new Lit(0),
            (var l, Lit { V: 1 }) => l,
            (Lit { V: 1 }, var r) => r,
            (var l, var r) => new Mul(l, r),
        },
        IfExpr iff => Rewrite(iff.A) switch
        {
            Lit { V: 0 } => Rewrite(iff.C),
            Lit => Rewrite(iff.B),
            var c => new IfExpr(c, Rewrite(iff.B), Rewrite(iff.C)),
        },
        _ => e,
    };

    private static int Hash(Expr e) => e switch
    {
        Lit lit => (lit.V * 3 + 1) % 1000003,
        Var v => (v.V * 5 + 2) % 1000003,
        Neg neg => (Hash(neg.A) * 7 + 3) % 1000003,
        Add add => (Hash(add.A) * 11 + Hash(add.B) * 13 + 5) % 1000003,
        Mul mul => (Hash(mul.A) * 17 + Hash(mul.B) * 19 + 7) % 1000003,
        IfExpr iff => (Hash(iff.A) * 23 + Hash(iff.B) * 29 + Hash(iff.C) * 31 + 11) % 1000003,
        _ => 0,
    };

    public static Func<object, object> MakeAction(int size)
    {
        Expr ast = Build(size, 17);
        return countObj =>
        {
            _ = (int)countObj;
            return Hash(Rewrite(ast));
        };
    }
}
