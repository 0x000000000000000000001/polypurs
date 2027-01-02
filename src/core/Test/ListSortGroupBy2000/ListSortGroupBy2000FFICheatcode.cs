// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.ListSortGroupBy2000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = new int[size];
        for (int i = 0; i < size; i++)
        {
            xs[i] = ((i + 1) * 73 + 19) % 199;
        }
        return countObj =>
        {
            int count = (int)countObj;
            int[] buf = new int[count];
            Array.Copy(xs, buf, count);
            Array.Sort(buf);
            int acc = 0;
            int i = 0;
            while (i < count)
            {
                int v = buf[i];
                int j = i + 1;
                while (j < count && buf[j] == v) j++;
                acc = (acc * 31 + v * (j - i)) % 1000003;
                i = j;
            }
            return acc;
        };
    }
}
