using System;
using System.Text;

namespace Test.StringCodeUnitsLengthUnicode1000FFICheatcode;

public static class FFI
{
    private const string Unit = "a\U0001F600\u00E9";

    public static Func<object, object> MakeAction(int size)
    {
        var sb = new StringBuilder(size * Unit.Length);
        for (int i = 0; i < size; i++) sb.Append(Unit);
        string input = sb.ToString();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            ReadOnlySpan<char> text = input.AsSpan(0, n * Unit.Length);
            return text.Length;
        };
    }
}
