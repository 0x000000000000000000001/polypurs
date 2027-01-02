// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.FoldableFoldMEffect5000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = new int[size];
        for (int i = 0; i < size; i++)
        {
            xs[i] = (i * 23 + 7) % 997;
        }
        return countObj =>
        {
            int count = (int)countObj;
            int refVal = 0;
            for (int i = 0; i < count; i++)
            {
                refVal = (refVal + i * 3) % 1000003;
            }
            for (int i = 0; i < count; i++)
            {
                refVal = (refVal + xs[i]) % 1000003;
            }
            int eRes = 0;
            for (int i = 0; i < count; i++)
            {
                if (xs[i] < 0)
                {
                    eRes = -1;
                    break;
                }
                eRes = (eRes + xs[i] * 5) % 1000003;
            }
            int effRes = 0;
            int r17 = refVal % 17;
            for (int i = 0; i < count; i++)
            {
                effRes = (effRes + xs[i] + r17) % 1000003;
            }
            return (eRes + effRes + refVal) % 1000003;
        };
    }
}
