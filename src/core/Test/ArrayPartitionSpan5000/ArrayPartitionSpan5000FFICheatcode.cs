// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.ArrayPartitionSpan5000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = new int[size];
        for (int i = 0; i < size; i++)
        {
            xs[i] = (i * 41 + 7) % 5000;
        }
        return countObj =>
        {
            int count = (int)countObj;
            int s1 = 0;
            int yesIdx = 0;
            int s2 = 0;
            bool spanOpen = true;
            int restLen = 0;
            for (int i = 0; i < count; i++)
            {
                int x = xs[i];
                if (x % 3 == 0)
                {
                    s1 = (s1 + ((x + yesIdx * 2) % 1000003)) % 1000003;
                    yesIdx++;
                }
                else if (spanOpen && x < 4500)
                {
                    s2 = (s2 + x) % 1000003;
                }
                else
                {
                    spanOpen = false;
                    restLen++;
                }
            }
            return (s1 + s2 + restLen) % 1000003;
        };
    }
}
