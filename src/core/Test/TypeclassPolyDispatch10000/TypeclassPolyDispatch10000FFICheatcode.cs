// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.TypeclassPolyDispatch10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] ints = new int[size];
        double[] nums = new double[size];
        int[] px = new int[size];
        int[] py = new int[size];
        for (int i = 0; i < size; i++)
        {
            ints[i] = (i * 13 + 5) % 97;
            nums[i] = ((i & 1) == 0 ? 1.5 : 0.5) + (i % 5 == 0 ? 2.0 : 0.25);
            px[i] = i % 53;
            py[i] = (i * 7) % 41;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int s1 = 0;
            double s2 = 0.0;
            int s3 = 0;
            int sx = 0;
            int sy = 0;
            for (int i = 0; i < count; i++)
            {
                s1 += ints[i];
                s2 += nums[i];
                s3 += ints[i];
                sx = (sx + px[i]) % 1000003;
                sy = (sy + py[i]) % 1000003;
            }
            return ((s1 % 1000003) + ((int)Math.Floor(s2) % 1000003) + (s3 % 1000003) + ((sx + sy) % 1000003)) % 1000003;
        };
    }
}
