// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;
using System.Text.RegularExpressions;

namespace Test.StringRegexTokenize1kFFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Concat(Enumerable.Repeat("let value42 = (alpha + beta9) * 123 - gamma\n", size));
        var re = new Regex(@"\A([a-zA-Z_][a-zA-Z0-9_]*|[0-9]+|[+*/=()-]+|[ \t\n]+)", RegexOptions.CultureInvariant);
        return countObj =>
        {
            _ = (int)countObj;
            string rem = input;
            int idx = 0;
            int acc = 0;
            while (rem.Length > 0)
            {
                Match m = re.Match(rem);
                if (!m.Success || m.Length == 0)
                {
                    break;
                }
                int len = m.Length;
                acc = unchecked(acc + len * (1 + (idx % 3)));
                rem = rem.Substring(len);
                idx++;
            }
            return acc;
        };
    }
}
