using System;
using System.Linq;

namespace Test.ArrayFoldlSum10000FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            return input.Take(n).Aggregate(0, (total, value) => total + value);
        };
    }
}
