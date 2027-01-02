using System;

namespace Test.ArrayEqNeqLast10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] left = new int[size];
        int[] right = new int[size];
        for (int i = 0; i < size; i++)
        {
            left[i] = i + 1;
            right[i] = i + 1;
        }
        if (size > 0) right[size - 1] = size + 1;
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, left.Length);
            for (int i = 0; i < n; i++)
            {
                if (left[i] != right[i]) return 0;
            }
            return 1;
        };
    }
}
