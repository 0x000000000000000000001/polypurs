using System;

namespace Test.PureAckermannCps33FFI;

public static class FFI
{
    private static int AckCps(int m, int n, Func<int, int> k)
    {
        if (m == 0) return k(n + 1);
        if (n == 0) return AckCps(m - 1, 1, k);
        return AckCps(m, n - 1, v => AckCps(m - 1, v, k));
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj => AckCps((int)countObj, 3, x => x);
    }
}
