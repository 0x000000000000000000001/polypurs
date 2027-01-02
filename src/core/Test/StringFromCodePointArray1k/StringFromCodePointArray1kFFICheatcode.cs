// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Text;

namespace Test.StringFromCodePointArray1kFFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        const string chunk = "a\U0001F600\u00E9";
        var initSb = new StringBuilder(chunk.Length * size + 1);
        for (int i = 0; i < size; i++)
        {
            initSb.Append(chunk);
        }
        initSb.Append('z');
        string sample = initSb.ToString();
        int[] cps = new int[size * 3 + 1];
        int cpLen = 0;
        for (int i = 0; i < sample.Length;)
        {
            int cp = char.ConvertToUtf32(sample, i);
            cps[cpLen++] = cp;
            i += cp > 0xFFFF ? 2 : 1;
        }

        return countObj =>
        {
            _ = (int)countObj;
            char[] buf = new char[cpLen * 2];
            int outLen = 0;
            for (int i = 0; i < cpLen; i++)
            {
                int cp = cps[i];
                if (cp <= 0xFFFF)
                {
                    buf[outLen++] = (char)cp;
                }
                else
                {
                    int u = cp - 0x10000;
                    buf[outLen++] = (char)(0xD800 + (u >> 10));
                    buf[outLen++] = (char)(0xDC00 + (u & 0x3FF));
                }
            }
            string s = new string(buf, 0, outLen);
            ReadOnlySpan<char> span = s.AsSpan();
            int total = 0;
            for (int i = 0; i < span.Length;)
            {
                char c = span[i];
                if (char.IsHighSurrogate(c) && i + 1 < span.Length)
                {
                    total = unchecked(total + char.ConvertToUtf32(c, span[i + 1]));
                    i += 2;
                }
                else
                {
                    total = unchecked(total + c);
                    i++;
                }
            }
            return total;
        };
    }
}
