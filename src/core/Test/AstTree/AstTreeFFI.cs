namespace Test.AstTreeFFI;

public static class FFI
{
    private abstract record Expr;
    private sealed record Val(int Value) : Expr;
    private sealed record Add(Expr Left, Expr Right) : Expr;
    private sealed record Mul(Expr Left, Expr Right) : Expr;
    private sealed record Sub(Expr Left, Expr Right) : Expr;

    private static Expr BuildTree(int depth) =>
        depth == 0
            ? new Val(1)
            : new Add(
                new Mul(new Val(depth), BuildTree(depth - 1)),
                new Sub(BuildTree(depth - 1), new Val(1)));

    private static int Eval(Expr expr) => expr switch
    {
        Val v => v.Value,
        Add a => Eval(a.Left) + Eval(a.Right),
        Mul m => Eval(m.Left) * Eval(m.Right),
        Sub s => Eval(s.Left) - Eval(s.Right),
        _ => 0,
    };

    public static int RunAstTreeFFI(int n) => Eval(BuildTree(n));
}
