using System;
using System.Linq;

namespace Test.ArrayEqNeqLast10000FFI;

public static class FFI
{
    private static bool EqArray<T>(Func<T, T, bool> equal, T[] left, T[] right, int count)
    {
        for (int i = 0; i < count; i++)
        {
            if (!equal(left[i], right[i])) return false;
        }
        return true;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] left = Enumerable.Range(1, size).ToArray();
        int[] right = Enumerable.Range(1, size).ToArray();
        if (size > 0) right[size - 1] = size + 1;
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, left.Length);
            return EqArray((a, b) => a == b, left, right, n) ? 1 : 0;
        };
    }
}
