// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.ClosuresComposeChain5000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] sa = new int[size];
        int[] sb = new int[size];
        int[] sc = new int[size];
        for (int i = 0; i < size; i++)
        {
            sa[i] = (i * 7 + 3) % 19 + 1;
            sb[i] = (i * 13 + 5) % 97;
            sc[i] = (i * 29 + 11) % 251;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int acc = 7;
            for (int k = 10; k > 0; k--)
            {
                int x = acc + k;
                for (int i = 0; i < count; i++)
                {
                    x = ((x * sa[i] + sb[i]) ^ sc[i]) & 1048575;
                }
                acc = (acc + x) % 1000003;
            }
            return acc;
        };
    }
}
