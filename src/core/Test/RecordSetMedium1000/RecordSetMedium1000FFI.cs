using System;

namespace Test.RecordSetMedium1000FFI;

public static class FFI
{
    private sealed record Medium(int A, int B, int C, int D, int E, int F, int G, int H);

    private static int Sum(Medium r) =>
        r.A + r.B + r.C + r.D + r.E + r.F + r.G + r.H;

    private static Medium Iterate(Func<Medium, Medium> f, int count, Medium initial)
    {
        Medium result = initial;
        for (int i = 0; i < count; i++) result = f(result);
        return result;
    }

    public static Func<object, object> MakeAction(int size)
    {
        Medium fixture = new Medium(1, 2, 3, 4, 5, 6, 7, 8);
        return countObj =>
        {
            int count = (int)countObj;
            Medium result = Iterate(r => r with { H = r.H + 1 }, count, fixture);
            return Sum(result) + Sum(fixture);
        };
    }
}
