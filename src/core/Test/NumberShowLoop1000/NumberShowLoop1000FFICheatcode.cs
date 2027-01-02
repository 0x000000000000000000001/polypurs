// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;

namespace Test.NumberShowLoop1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        double[] nums = new double[size];
        for (int i = 0; i < size; i++)
        {
            int r = i & 3;
            if (r == 0) nums[i] = (i % 97) + 0.25;
            else if (r == 1) nums[i] = -((i % 53) + 1 + 0.5);
            else if (r == 2) nums[i] = (i % 89) + 1;
            else nums[i] = (i % 41) + 0.75;
        }

        return countObj =>
        {
            int count = (int)countObj;
            Span<char> buf = stackalloc char[32];
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                if (nums[i].TryFormat(buf, out int written, "G", CultureInfo.InvariantCulture))
                {
                    ReadOnlySpan<char> span = buf.Slice(0, written);
                    bool hasDotOrExp = false;
                    for (int j = 0; j < span.Length; j++)
                    {
                        char c = span[j];
                        if (c == '.' || c == 'e' || c == 'E')
                        {
                            hasDotOrExp = true;
                            break;
                        }
                    }
                    acc = unchecked(acc + (hasDotOrExp ? written : written + 2));
                }
            }
            return acc;
        };
    }
}
