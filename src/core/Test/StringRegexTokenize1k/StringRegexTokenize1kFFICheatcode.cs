// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Text;
using System.Text.RegularExpressions;

namespace Test.StringRegexTokenize1kFFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        const string chunk = "let value42 = (alpha + beta9) * 123 - gamma\n";
        var sb = new StringBuilder(chunk.Length * size);
        for (int i = 0; i < size; i++)
        {
            sb.Append(chunk);
        }
        string input = sb.ToString();
        var re = new Regex(@"\G([a-zA-Z_][a-zA-Z0-9_]*|[0-9]+|[+*/=()-]+|[ \t\n]+)", RegexOptions.Compiled | RegexOptions.CultureInvariant);
        return countObj =>
        {
            _ = (int)countObj;
            int pos = 0;
            int idx = 0;
            int acc = 0;
            int n = input.Length;
            while (pos < n)
            {
                Match m = re.Match(input, pos);
                if (!m.Success || m.Length == 0)
                {
                    break;
                }
                acc = unchecked(acc + m.Length * (1 + (idx % 3)));
                pos += m.Length;
                idx++;
            }
            return acc;
        };
    }
}
