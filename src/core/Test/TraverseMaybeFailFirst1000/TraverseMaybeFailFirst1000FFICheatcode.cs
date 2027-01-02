using System;

namespace Test.TraverseMaybeFailFirst1000FFICheatcode;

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
            int rejected = 1;
            int[] result = new int[n];
            bool valid = true;
            for (int i = 0; i < n; i++)
            {
                int value = input[i];
                if (value == rejected) valid = false;
                else result[i] = value + 1;
            }
            return valid ? WeightedChecksum(result) : -1;
        };
    }
}
