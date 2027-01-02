using System;
using System.Linq;
using System.Text;

namespace Test.StringSplit1000FFI;

public static class FFI
{
    private static int Checksum(string text) =>
        text.EnumerateRunes().Aggregate(0, (total, rune) => total + rune.Value);

    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Join(",", Enumerable.Repeat("abc", size));
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            int len = n > 0 ? n * 4 - 1 : 0;
            string text = n == size ? input : input.Substring(0, len);
            string[] parts = text.Split(',');
            return parts.Aggregate(parts.Length, (total, part) => total + Checksum(part));
        };
    }
}
