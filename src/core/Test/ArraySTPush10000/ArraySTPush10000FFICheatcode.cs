using System;
using System.Collections.Generic;

namespace Test.ArraySTPush10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            var arr = new List<int>();
            for (int i = 1; i <= count; i++) arr.Add(i);
            int total = 0;
            for (int i = 0; i < arr.Count; i++)
            {
                total += (1 + (i & 1)) * arr[i];
            }
            return total;
        };
    }
}
