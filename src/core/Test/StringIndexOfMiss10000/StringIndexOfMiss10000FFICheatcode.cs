using System;

namespace Test.StringIndexOfMiss10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string input = new string('a', size) + "needle";
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            ReadOnlySpan<char> span = n == size
                ? input.AsSpan()
                : (input.Substring(0, n) + "needle").AsSpan();
            return span.IndexOf("absent", StringComparison.Ordinal);
        };
    }
}
