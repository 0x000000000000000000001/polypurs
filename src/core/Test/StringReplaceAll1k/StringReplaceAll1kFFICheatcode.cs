// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Text;

namespace Test.StringReplaceAll1kFFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        const string chunk = "abc_foo_12";
        var sb = new StringBuilder(chunk.Length * size);
        for (int i = 0; i < size; i++)
        {
            sb.Append(chunk);
        }
        string input = sb.ToString();
        return countObj =>
        {
            _ = (int)countObj;
            string outStr = input.Replace("foo", "barbaz", StringComparison.Ordinal);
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
