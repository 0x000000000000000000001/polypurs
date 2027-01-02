using System;

namespace Test.RecordSetLarge1000FFICheatcode;

public static class FFI
{
    private struct Large
    {
        public int A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P;
    }

    private static int Sum(Large r) =>
        r.A + r.B + r.C + r.D + r.E + r.F + r.G + r.H
        + r.I + r.J + r.K + r.L + r.M + r.N + r.O + r.P;

    public static Func<object, object> MakeAction(int size)
    {
        Large fixture = new Large
        {
            A = 1, B = 2, C = 3, D = 4, E = 5, F = 6, G = 7, H = 8,
            I = 9, J = 10, K = 11, L = 12, M = 13, N = 14, O = 15, P = 16,
        };
        return countObj =>
        {
            int count = (int)countObj;
            Large result = fixture;
            for (int i = 0; i < count; i++) result.P++;
            return Sum(result) + Sum(fixture);
        };
    }
}
