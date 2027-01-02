// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.FoldableTraverseEffect1000FFICheatcode;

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
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                acc = unchecked(acc + input[i]);
                outArr[i] = acc;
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
