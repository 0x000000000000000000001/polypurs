using System;

namespace Test.ArrayMap10000FFICheatcode;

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
        int[] input = new int[size];
        for (int i = 0; i < size; i++) input[i] = i + 1;
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            int[] result = new int[n];
            for (int i = 0; i < n; i++) result[i] = input[i] + 1;
            return WeightedChecksum(result);
        };
    }
}
