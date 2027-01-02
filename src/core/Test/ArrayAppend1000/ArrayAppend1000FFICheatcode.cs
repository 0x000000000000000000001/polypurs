using System;

namespace Test.ArrayAppend1000FFICheatcode;

public static class FFI
{
    private static int WeightedChecksum(int[] values)
    {
        int total = 0;
        for (int i = 0; i < values.Length; i++)
        {
            total += (1 + (i & 1)) * values[i];
        }
        return total;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] left = new int[size];
        int[] right = new int[size];
        for (int i = 0; i < size; i++)
        {
            left[i] = i + 1;
            right[i] = size + i + 1;
        }
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, left.Length);
            int[] result = new int[n * 2];
            Array.Copy(left, 0, result, 0, n);
            Array.Copy(right, 0, result, n, n);
            return WeightedChecksum(result);
        };
    }
}
