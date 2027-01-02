// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.TailRecMEither10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int a = 1;
            int b = 2;
            for (int i = 0; i < count; i++)
            {
                if (a < 0) return -1;
                int na = (a + b + i) % 1000003;
                int nb = (b * 3 + a + 1) % 1000003;
                a = na;
                b = nb;
            }
            return (a * 7 + b * 13) % 1000003;
        };
    }
}
