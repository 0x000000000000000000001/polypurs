using System;
using System.Linq;
using System.Text;

namespace Test.StringTakeCodePointsUnicode1500FFI;

public static class FFI
{
    private const string Unit = "a\U0001F600\u00E9";

    private static int Checksum(string text) =>
        text.EnumerateRunes().Aggregate(0, (total, rune) => total + rune.Value);

    private static string TakeCodePoints(int take, string text) =>
        string.Concat(text.EnumerateRunes().Take(take).Select(rune => rune.ToString()));

    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Concat(Enumerable.Repeat(Unit, size));
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            string text = n == size ? input : input.Substring(0, n * Unit.Length);
            int take = n + n / 2;
            return Checksum(TakeCodePoints(take, text));
        };
    }
}
