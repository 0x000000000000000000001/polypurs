using System;

namespace Test.ArrayFoldlSum10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] input = new int[size];
        for (int i = 0; i < size; i++) input[i] = i + 1;
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            int total = 0;
            for (int i = 0; i < n; i++) total += input[i];
            return total;
        };
    }
}
