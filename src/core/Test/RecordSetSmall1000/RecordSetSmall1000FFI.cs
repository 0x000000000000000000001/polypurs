using System;

namespace Test.RecordSetSmall1000FFI;

public static class FFI
{
    private sealed record Small(int A, int B);

    private static int Sum(Small r) => r.A + r.B;

    private static Small Iterate(Func<Small, Small> f, int count, Small initial)
    {
        Small result = initial;
        for (int i = 0; i < count; i++) result = f(result);
        return result;
    }

    public static Func<object, object> MakeAction(int size)
    {
        Small fixture = new Small(1, 2);
        return countObj =>
        {
            int count = (int)countObj;
            Small result = Iterate(r => r with { B = r.B + 1 }, count, fixture);
            return Sum(result) + Sum(fixture);
        };
    }
}
