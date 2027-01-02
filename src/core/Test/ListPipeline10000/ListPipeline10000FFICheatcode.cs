// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.ListPipeline10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int m = count >> 1;
            int[] arr = new int[m];
            for (int i = 0; i < m; i++)
            {
                arr[i] = (((i + 1) * 2) * 3 + 1) % 1000003;
            }
            int acc = 0;
            for (int i = 0; i < m; i++)
            {
                acc = (acc + ((arr[i] + arr[m - 1 - i]) % 1000003)) % 1000003;
            }
            return acc;
        };
    }
}
