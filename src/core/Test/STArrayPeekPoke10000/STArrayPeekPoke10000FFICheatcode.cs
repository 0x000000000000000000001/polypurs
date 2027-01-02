using System;

namespace Test.STArrayPeekPoke10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] input = new int[size];
        for (int i = 0; i < size; i++) input[i] = i + 1;
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            int[] arr = new int[n];
            Array.Copy(input, arr, n);
            for (int i = 0; i < n; i++) arr[i] = arr[i] + 1;
            int total = 0;
            for (int i = 0; i < n; i++)
            {
                total += (1 + (i & 1)) * arr[i];
            }
            return total;
        };
    }
}
