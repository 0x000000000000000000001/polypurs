// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Text;

namespace Test.StringUnconsCountPrefix1kFFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        const string chunk = "alpha123 + beta_45 = gamma9; ";
        var sb = new StringBuilder(chunk.Length * size);
        for (int i = 0; i < size; i++)
        {
            sb.Append(chunk);
        }
        string input = sb.ToString();
        return countObj =>
        {
            _ = (int)countObj;
            ReadOnlySpan<char> s = input.AsSpan();
            int pos = 0;
            int idx = 0;
            int acc = 0;
            int n = s.Length;
            while (pos < n)
            {
                char code = s[pos++];
                if ((code >= 'a' && code <= 'z') || (code >= 'A' && code <= 'Z') || (code >= '0' && code <= '9') || code == '_')
                {
                    int start = pos;
                    while (pos < n)
                    {
                        char c = s[pos];
                        if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_')
                        {
                            pos++;
                        }
                        else
                        {
                            break;
                        }
                    }
                    acc = unchecked(acc + (1 + (pos - start)) * (1 + (idx % 3)) + code);
                }
                else
                {
                    acc = unchecked(acc + code);
                }
                idx++;
            }
            return acc;
        };
    }
}
