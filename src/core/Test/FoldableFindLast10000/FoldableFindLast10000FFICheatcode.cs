// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.FoldableFindLast10000FFICheatcode;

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
            int a = 0;
            for (int i = 0; i < count; i++)
            {
                if (input[i] == 9999)
                {
                    a = input[i];
                    break;
                }
            }
            int b = -1;
            for (int i = 0; i < count; i++)
            {
                if (input[i] == -1)
                {
                    b = input[i];
                    break;
                }
            }
            return a + b;
        };
    }
}
