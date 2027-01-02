// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.FunctionsCurried5Loop10000FFI;

public static class FFI
{
    private static readonly Func<int, Func<int, Func<int, Func<int, Func<int, int>>>>> Calc5 =
        a => b => c => d => e => (a * 3 + b * 2 + c - d + e) % 1000003;

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int acc = 1;
            for (int i = 0; i < count; i++)
            {
                acc = Calc5(acc)(i + 1)(i % 17)(i % 7)((i % 13) + 1);
            }
            return acc;
        };
    }
}
