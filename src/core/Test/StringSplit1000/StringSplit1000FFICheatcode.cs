using System;
using System.Text;

namespace Test.StringSplit1000FFICheatcode;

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
        var sb = new StringBuilder(size * 4);
        for (int i = 0; i < size; i++)
        {
            if (i > 0) sb.Append(',');
            sb.Append("abc");
        }
        string input = sb.ToString();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            int len = n > 0 ? n * 4 - 1 : 0;
            string text = n == size ? input : input.Substring(0, len);
            string[] parts = text.Split(',');
            int total = parts.Length;
            for (int i = 0; i < parts.Length; i++)
            {
                total += Checksum(parts[i]);
            }
            return total;
        };
    }
}
