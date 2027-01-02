// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Text;

namespace Test.StringCharEnumFold2000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int reps)
    {
        const string chunk = "Hello_World_0123_\u00E9\u00E0\u00FC_PureScript_";
        var sb = new StringBuilder(chunk.Length * reps);
        for (int i = 0; i < reps; i++)
        {
            sb.Append(chunk);
        }
        string big = sb.ToString();
        return countObj =>
        {
            _ = (int)countObj;
            ReadOnlySpan<char> src = big.AsSpan();
            int n = src.Length;
            char[] codes = new char[n];
            for (int i = 0; i < n; i++)
            {
                int c = src[i];
                codes[i] = (char)((c >= 97 && c <= 122) ? c - 32 : (c >= 65 && c <= 90) ? c + 32 : (c >= 224 && c <= 246) ? c - 32 : c);
            }
            int hash = 0;
            for (int i = 0; i < n; i++)
            {
                hash = (hash * 31 + codes[i]) % 1000003;
            }
            return (hash + n) % 1000003;
        };
    }
}
