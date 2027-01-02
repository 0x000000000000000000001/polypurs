// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;

namespace Test.ArrayNub1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] input = new int[size];
        for (int i = 0; i < size; i++)
        {
            input[i] = (i * 37 + 13) % 251;
        }
        return countObj =>
        {
            int count = (int)countObj;
            var seen = new HashSet<int>(count);
            int[] outArr = new int[count];
            int outLen = 0;
            for (int i = 0; i < count; i++)
            {
                int v = input[i];
                if (seen.Add(v))
                {
                    outArr[outLen++] = v;
                }
            }
            int total = 0;
            for (int i = 0; i < outLen; i++)
            {
                total = unchecked(total + (1 + (i & 1)) * outArr[i]);
            }
            return total;
        };
    }
}
