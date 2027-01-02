using System;
using System.Linq;

namespace Test.PurePatternMatch10000FFI;

public static class FFI
{
    private abstract record Op;
    private sealed record Lit(int X) : Op;
    private sealed record Neg(int X) : Op;
    private sealed record Add(int A, int B) : Op;
    private sealed record Sub(int A, int B) : Op;
    private sealed record Mul(int A, int B) : Op;
    private sealed record Select(int C, int T, int F) : Op;

    private static Op MkOp(int i) => (i % 6) switch
    {
        0 => new Lit(i % 97),
        1 => new Neg(i % 53),
        2 => new Add(i % 41, i % 29),
        3 => new Sub(i % 83, i % 19),
        4 => new Mul(i % 17, (i % 13) + 1),
        _ => new Select(i % 3, i % 61, i % 37),
    };

    private static int EvalOp(Op op) => op switch
    {
        Lit l => l.X,
        Neg n => -n.X,
        Add a => a.A + a.B,
        Sub s => s.A - s.B,
        Mul m => m.A * m.B,
        Select sel => sel.C == 0 ? sel.T : sel.F,
        _ => 0,
    };

    public static Func<object, object> MakeAction(int size)
    {
        Op[] ops = Enumerable.Range(0, size).Select(MkOp).ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, ops.Length);
            return ops.Take(n).Aggregate(0, (acc, op) => acc + EvalOp(op));
        };
    }
}
