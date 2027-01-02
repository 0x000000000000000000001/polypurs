// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.UnfoldableUnfoldrRange10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int[] arr = new int[count];
            for (int i = 0; i < count; i++)
            {
                arr[i] = i + 1;
            }
            int total = 0;
            for (int i = 0; i < count; i++)
            {
                total = unchecked(total + (1 + (i & 1)) * arr[i]);
            }
            return total;
        };
    }
}
