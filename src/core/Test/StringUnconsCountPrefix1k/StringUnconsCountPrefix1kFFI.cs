// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.StringUnconsCountPrefix1kFFI;

public static class FFI
{
    private static bool IsIdent(char c) =>
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_';

    private static (char Head, string Tail)? Uncons(string s) =>
        s.Length == 0 ? null : (s[0], s.Substring(1));

    private static int CountPrefix(Func<char, bool> pred, string s)
    {
        int i = 0;
        while (i < s.Length && pred(s[i]))
        {
            i++;
        }
        return i;
    }

    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Concat(Enumerable.Repeat("alpha123 + beta_45 = gamma9; ", size));
        return countObj =>
        {
            _ = (int)countObj;
            string rem = input;
            int idx = 0;
            int acc = 0;
            while (Uncons(rem) is (char head, string tail))
            {
                if (IsIdent(head))
                {
                    int restLen = CountPrefix(IsIdent, tail);
                    acc = unchecked(acc + (1 + restLen) * (1 + (idx % 3)) + head);
                    rem = tail.Substring(restLen);
                }
                else
                {
                    acc = unchecked(acc + head);
                    rem = tail;
                }
                idx++;
            }
            return acc;
        };
    }
}
