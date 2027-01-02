using System;
using System.Collections.Generic;

namespace Test.ArrayFilter10000FFICheatcode;

public static class FFI
{
    private static int WeightedChecksum(List<int> values)
    {
        int total = 0;
        for (int i = 0; i < values.Count; i++)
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
            var result = new List<int>(n / 2);
            for (int i = 0; i < n; i++)
            {
                int value = input[i];
                if ((value & 1) == 0) result.Add(value);
            }
            return WeightedChecksum(result);
        };
    }
}
