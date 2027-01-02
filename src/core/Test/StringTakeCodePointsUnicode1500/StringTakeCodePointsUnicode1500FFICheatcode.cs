using System;
using System.Text;

namespace Test.StringTakeCodePointsUnicode1500FFICheatcode;

public static class FFI
{
    private const string Unit = "a\U0001F600\u00E9";

    private static int Checksum(string text)
    {
        int total = 0;
        foreach (Rune rune in text.EnumerateRunes())
        {
            total += rune.Value;
        }
        return total;
    }

    private static string TakeCodePoints(int take, string text, int limitChars)
    {
        int end = 0;
        int seen = 0;
        while (seen < take && end < limitChars)
        {
            end += char.IsHighSurrogate(text[end]) && end + 1 < limitChars && char.IsLowSurrogate(text[end + 1]) ? 2 : 1;
            seen++;
        }
        return text.Substring(0, end);
    }

    public static Func<object, object> MakeAction(int size)
    {
        var sb = new StringBuilder(size * Unit.Length);
        for (int i = 0; i < size; i++) sb.Append(Unit);
        string input = sb.ToString();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            string taken = TakeCodePoints(n + n / 2, input, n * Unit.Length);
            return Checksum(taken);
        };
    }
}
