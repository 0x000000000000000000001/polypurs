// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.LazyChain100FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int total = 0;
            for (int r = 10; r > 0; r--)
            {
                int x = r;
                for (int k = count; k > 0; k--)
                {
                    x = (x + k) % 1000003;
                    x = (x * 2 + 1) % 1000003;
                    x = (x + k) % 1000003;
                }
                total = unchecked(total + x);
            }
            return total;
        };
    }
}
