// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Text;

namespace Test.FoldableFoldMapString100FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[] input = new int[size];
        for (int i = 0; i < size; i++)
        {
            input[i] = i + 1;
        }
        return countObj =>
        {
            int count = (int)countObj;
            var sb = new StringBuilder(count * 4);
            for (int i = 0; i < count; i++)
            {
                sb.Append(input[i].ToString(CultureInfo.InvariantCulture));
                sb.Append(',');
            }
            string outStr = sb.ToString();
            ReadOnlySpan<char> span = outStr.AsSpan();
            int total = 0;
            for (int i = 0; i < span.Length; i++)
            {
                total = unchecked(total + span[i]);
            }
            return total;
        };
    }
}
