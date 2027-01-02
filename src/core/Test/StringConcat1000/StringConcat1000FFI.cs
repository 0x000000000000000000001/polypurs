using System;
using System.Linq;
using System.Text;

namespace Test.StringConcat1000FFI;

public static class FFI
{
    private static int Checksum(string text) =>
        text.EnumerateRunes().Aggregate(0, (total, rune) => total + rune.Value);

    public static Func<object, object> MakeAction(int size)
    {
        string[] input = Enumerable.Repeat("ab", size).ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            string concatenated = input.Take(n).Aggregate(string.Empty, (left, right) => left + right);
            return Checksum(concatenated);
        };
    }
}
