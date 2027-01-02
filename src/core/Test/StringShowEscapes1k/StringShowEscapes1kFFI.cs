// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.StringShowEscapes1kFFI;

public static class FFI
{
    private static string EscapeChar(char c) => c switch
    {
        '"' => "\\\"",
        '\\' => "\\\\",
        '\n' => "\\n",
        '\r' => "\\r",
        '\t' => "\\t",
        _ => c.ToString(),
    };

    private static string ShowStr(string s) =>
        "\"" + string.Concat(s.Select(EscapeChar)) + "\"";

    private static int Checksum(string s) =>
        s.Aggregate(0, (t, c) => unchecked(t + c));

    public static Func<object, object> MakeAction(int size)
    {
        string input = string.Concat(Enumerable.Repeat("line\"a\\b\tc\n123456789", size));
        return countObj =>
        {
            _ = (int)countObj;
            return Checksum(ShowStr(input));
        };
    }
}
