// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.FunctionsUncurriedFn5Loop10000FFICheatcode;

public static class FFI
{
    private static int Calc5(int a, int b, int c, int d, int e) =>
        (a * 3 + b * 2 + c - d + e) % 1000003;

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int acc = 1;
            for (int i = 0; i < count; i++)
            {
                acc = Calc5(acc, i + 1, i % 17, i % 7, (i % 13) + 1);
            }
            return acc;
        };
    }
}
