using System;

namespace Test.StringIndexOfMiss10000FFI;

public static class FFI
{
    private static int? IndexOfPattern(string pattern, string text)
    {
        int index = text.IndexOf(pattern, StringComparison.Ordinal);
        return index >= 0 ? index : null;
    }

    public static Func<object, object> MakeAction(int size)
    {
        string input = new string('a', size) + "needle";
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            string text = n == size ? input : input.Substring(0, n) + "needle";
            return IndexOfPattern("absent", text) ?? -1;
        };
    }
}
