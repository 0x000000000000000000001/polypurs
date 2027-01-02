// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.EitherTraverse1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = new int[size];
        for (int i = 0; i < size; i++)
        {
            xs[i] = i + 1;
        }
        return countObj =>
        {
            int count = (int)countObj;
            int[] out1 = new int[count];
            bool ok1 = true;
            for (int i = 0; i < count; i++)
            {
                if (xs[i] > 2000)
                {
                    ok1 = false;
                    break;
                }
                out1[i] = xs[i] * 3 + 1;
            }
            int s1 = -1;
            if (ok1)
            {
                s1 = 0;
                for (int i = 0; i < count; i++)
                {
                    s1 = (s1 + out1[i]) % 1000003;
                }
            }
            bool ok2 = true;
            for (int i = 0; i < count; i++)
            {
                if (xs[i] > 950)
                {
                    ok2 = false;
                    break;
                }
            }
            return s1 + (ok2 ? count : 77);
        };
    }
}
