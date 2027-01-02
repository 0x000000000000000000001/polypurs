using System;
using System.Linq;

namespace Test.ArrayOpsFFI;

public static class FFI
{
    private static int[] RangeFromOne(int end)
    {
        int size = Math.Abs(end - 1) + 1;
        int direction = end >= 1 ? 1 : -1;
        int[] values = new int[size];
        for (int i = 0; i < size; i++)
        {
            values[i] = 1 + direction * i;
        }
        return values;
    }

    public static int RunArrayOpsFFI(int end)
    {
        int[] values = RangeFromOne(end);
        int[] evens = values.Where(v => v % 2 == 0).ToArray();
        return evens.Aggregate(0, (sum, v) => sum + v);
    }
}
