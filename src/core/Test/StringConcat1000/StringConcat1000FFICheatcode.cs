using System;
using System.Text;

namespace Test.StringConcat1000FFICheatcode;

public static class FFI
{
    private static int Checksum(string text)
    {
        int total = 0;
        foreach (Rune rune in text.EnumerateRunes())
        {
            total += rune.Value;
        }
        return total;
    }

    public static Func<object, object> MakeAction(int size)
    {
        string[] input = new string[size];
        for (int i = 0; i < size; i++) input[i] = "ab";
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            var sb = new StringBuilder(n * 2);
            for (int i = 0; i < n; i++) sb.Append(input[i]);
            return Checksum(sb.ToString());
        };
    }
}
