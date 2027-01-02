using System;

namespace Test.DslFreeRun2000FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n < 0) n = 0;
            int st = 17;
            int em = 0;
            for (int x = 0; x < n; x++)
            {
                st = (st + x * 3 + 7) % Mod;
                if ((x & 3) == 0)
                {
                    em = (em * 31 + st) % Mod;
                }
            }
            return (st * 7 + em) % Mod;
        };
    }
}
