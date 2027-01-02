// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.TransformersReaderStateEffect1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int st = 1;
            int refVal = 7;
            const int mul = 1103515245;
            const int bias = 12345;
            const int mask = 1048575;
            for (int i = 0; i < count; i++)
            {
                st = unchecked(st * mul + bias + i) & mask;
                if ((i & 3) == 0)
                {
                    refVal = unchecked(refVal + st) & mask;
                }
            }
            return unchecked(st + refVal) & mask;
        };
    }
}
