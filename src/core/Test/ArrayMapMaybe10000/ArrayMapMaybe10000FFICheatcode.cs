using System;
using System.Collections.Generic;

namespace Test.ArrayMapMaybe10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] input = new int[size];
        for (int i = 0; i < size; i++) input[i] = i + 1;
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            var result = new List<int>(n);
            for (int i = 0; i < n; i++)
            {
                int x = input[i];
                if (x % 3 != 0) result.Add(x * 2 + 1);
            }
            int total = 0;
            for (int i = 0; i < result.Count; i++)
            {
                total += (1 + (i & 1)) * result[i];
            }
            return total;
        };
    }
}
