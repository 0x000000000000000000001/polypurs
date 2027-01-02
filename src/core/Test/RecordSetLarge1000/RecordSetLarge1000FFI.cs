using System;

namespace Test.RecordSetLarge1000FFI;

public static class FFI
{
    private sealed record Large(
        int A, int B, int C, int D,
        int E, int F, int G, int H,
        int I, int J, int K, int L,
        int M, int N, int O, int P);

    private static int Sum(Large r) =>
        r.A + r.B + r.C + r.D + r.E + r.F + r.G + r.H
        + r.I + r.J + r.K + r.L + r.M + r.N + r.O + r.P;

    private static Large Iterate(Func<Large, Large> f, int count, Large initial)
    {
        Large result = initial;
        for (int i = 0; i < count; i++) result = f(result);
        return result;
    }

    public static Func<object, object> MakeAction(int size)
    {
        Large fixture = new Large(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);
        return countObj =>
        {
            int count = (int)countObj;
            Large result = Iterate(r => r with { P = r.P + 1 }, count, fixture);
            return Sum(result) + Sum(fixture);
        };
    }
}
