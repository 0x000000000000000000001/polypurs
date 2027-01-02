using System;
using System.Linq;
using System.Text;

namespace Test.StringCodePointsLengthUnicode1000FFI;

public static class FFI
{
    private const string Unit = "a\U0001F600\u00E9";

    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Concat(Enumerable.Repeat(Unit, size));
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, size);
            string text = n == size ? input : input.Substring(0, n * Unit.Length);
            return text.EnumerateRunes().ToArray().Length;
        };
    }
}
