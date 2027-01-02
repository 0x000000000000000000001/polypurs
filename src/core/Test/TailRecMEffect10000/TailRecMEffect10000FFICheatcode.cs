// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.TailRecMEffect10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int v = 1;
            for (int i = 0; i < count; i++)
            {
                v = (v * 3 + i + 7) % 1000003;
            }
            return v;
        };
    }
}
