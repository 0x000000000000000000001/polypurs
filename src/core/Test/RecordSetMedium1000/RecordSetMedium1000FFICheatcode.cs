using System;

namespace Test.RecordSetMedium1000FFICheatcode;

public static class FFI
{
    private struct Medium
    {
        public int A, B, C, D, E, F, G, H;
    }

    private static int Sum(Medium r) =>
        r.A + r.B + r.C + r.D + r.E + r.F + r.G + r.H;

    public static Func<object, object> MakeAction(int size)
    {
        Medium fixture = new Medium { A = 1, B = 2, C = 3, D = 4, E = 5, F = 6, G = 7, H = 8 };
        return countObj =>
        {
            int count = (int)countObj;
            Medium result = fixture;
            for (int i = 0; i < count; i++) result.H++;
            return Sum(result) + Sum(fixture);
        };
    }
}
