// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Text;

namespace Test.StringShowEscapes1kFFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        const string chunk = "line\"a\\b\tc\n123456789";
        var initSb = new StringBuilder(chunk.Length * size);
        for (int i = 0; i < size; i++)
        {
            initSb.Append(chunk);
        }
        string input = initSb.ToString();
        return countObj =>
        {
            _ = (int)countObj;
            var sb = new StringBuilder(input.Length + input.Length / 4 + 2);
            sb.Append('"');
            ReadOnlySpan<char> src = input.AsSpan();
            for (int i = 0; i < src.Length; i++)
            {
                char c = src[i];
                switch (c)
                {
                    case '"': sb.Append("\\\""); break;
                    case '\\': sb.Append("\\\\"); break;
                    case '\n': sb.Append("\\n"); break;
                    case '\r': sb.Append("\\r"); break;
                    case '\t': sb.Append("\\t"); break;
                    default: sb.Append(c); break;
                }
            }
            sb.Append('"');
            string outStr = sb.ToString();
            ReadOnlySpan<char> outSpan = outStr.AsSpan();
            int total = 0;
            for (int i = 0; i < outSpan.Length; i++)
            {
                total = unchecked(total + outSpan[i]);
            }
            return total;
        };
    }
}
