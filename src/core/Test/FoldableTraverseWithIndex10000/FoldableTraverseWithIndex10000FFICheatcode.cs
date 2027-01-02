// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.FoldableTraverseWithIndex10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] input = new int[size];
        for (int i = 0; i < size; i++)
        {
            input[i] = i + 1;
        }
        return countObj =>
        {
            int count = (int)countObj;
            int[] outArr = new int[count];
            for (int i = 0; i < count; i++)
            {
                int x = input[i];
                if (x <= 0) return -1;
                outArr[i] = x + (i % 7);
            }
            int total = 0;
            for (int i = 0; i < count; i++)
            {
                total = unchecked(total + (1 + (i & 1)) * outArr[i]);
            }
            return total;
        };
    }
}
