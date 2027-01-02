// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.SetOps1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] asArr = new int[size];
        int[] bsArr = new int[size];
        int[] qsArr = new int[size];
        for (int i = 0; i < size; i++)
        {
            asArr[i] = (i * 37 + 11) % 1500;
            bsArr[i] = 500 + ((i * 43 + 7) % 1500);
            qsArr[i] = (i * 29) % 2200;
        }

        return countObj =>
        {
            int count = (int)countObj;
            byte[] sa = new byte[2200];
            byte[] sb = new byte[2200];
            for (int i = 0; i < count; i++)
            {
                sa[asArr[i]] = 1;
                sb[bsArr[i]] = 1;
            }
            int suSize = 0;
            int s1 = 0;
            int s2 = 0;
            for (int x = 0; x < 2200; x++)
            {
                if (sa[x] != 0 || sb[x] != 0) suSize++;
                if (sa[x] != 0)
                {
                    if (sb[x] != 0) s1 = (s1 + x) % 1000003;
                    else s2 = (s2 + x) % 1000003;
                }
            }
            int hits = 0;
            for (int i = 0; i < count; i++)
            {
                int x = qsArr[i];
                if (sa[x] != 0 || sb[x] != 0) hits++;
            }
            return (hits * 13 + s1 + s2 + suSize) % 1000003;
        };
    }
}
