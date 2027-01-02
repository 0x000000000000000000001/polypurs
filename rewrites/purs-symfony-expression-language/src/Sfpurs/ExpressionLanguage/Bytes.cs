using System;
using System.Globalization;
using System.Text;

namespace Sfpurs.ExpressionLanguage.Bytes;

public static class FFI
{
    [ThreadStatic] private static string? _longStr;
    [ThreadStatic] private static byte[]? _longBuf;
    [ThreadStatic] private static string? _shortStr;
    [ThreadStatic] private static byte[]? _shortBuf;

    private static bool IsAscii(string s)
    {
        for (int i = 0; i < s.Length; i++)
        {
            if (s[i] > 0x7f) return false;
        }
        return true;
    }

    private static byte[]? GetBuf(string s)
    {
        if (ReferenceEquals(s, _longStr)) return _longBuf;
        if (ReferenceEquals(s, _shortStr)) return _shortBuf;
        byte[]? buf = IsAscii(s) ? null : Encoding.UTF8.GetBytes(s);
        if (s.Length >= 16)
        {
            _longStr = s;
            _longBuf = buf;
        }
        else
        {
            _shortStr = s;
            _shortBuf = buf;
        }
        return buf;
    }

    public static int ByteLength(string s)
    {
        byte[]? buf = GetBuf(s);
        return buf is null ? s.Length : buf.Length;
    }

    public static int ByteAt(int i, string s)
    {
        byte[]? buf = GetBuf(s);
        if (buf is null)
        {
            return (uint)i < (uint)s.Length ? (int)s[i] : -1;
        }
        return (uint)i < (uint)buf.Length ? (int)buf[i] : -1;
    }

    public static string ByteSlice(int start, int end, string s)
    {
        byte[]? buf = GetBuf(s);
        if (buf is null)
        {
            int a = start < 0 ? 0 : start;
            int b = end > s.Length ? s.Length : end;
            return b <= a ? string.Empty : s.Substring(a, b - a);
        }
        int ba = start < 0 ? 0 : start;
        int bb = end > buf.Length ? buf.Length : end;
        return bb <= ba ? string.Empty : Encoding.UTF8.GetString(buf, ba, bb - ba);
    }

    public static int IndexOfFrom(string needle, int from, string s)
    {
        byte[]? buf = GetBuf(s);
        if (buf is null)
        {
            if (from < 0 || from > s.Length) return -1;
            return s.IndexOf(needle, from, StringComparison.Ordinal);
        }
        if (from < 0 || from > buf.Length) return -1;
        byte[] pat = Encoding.UTF8.GetBytes(needle);
        int idx = buf.AsSpan(from).IndexOf(pat);
        return idx < 0 ? -1 : from + idx;
    }

    public static string NormalizeWs(string s)
    {
        bool needsCopy = false;
        for (int i = 0; i < s.Length; i++)
        {
            char c = s[i];
            if (c == '\r' || c == '\n' || c == '\t' || c == '\v' || c == '\f')
            {
                needsCopy = true;
                break;
            }
        }
        if (!needsCopy) return s;
        char[] chars = s.ToCharArray();
        for (int i = 0; i < chars.Length; i++)
        {
            char c = chars[i];
            if (c == '\r' || c == '\n' || c == '\t' || c == '\v' || c == '\f')
            {
                chars[i] = ' ';
            }
        }
        return new string(chars);
    }

    public static string JoinStrings(string[] parts) => string.Concat(parts);

    public static double ParseFloatRaw(string s) =>
        double.TryParse(s.Trim(), NumberStyles.Float, CultureInfo.InvariantCulture, out double v) ? v : 0.0;

    public static string FormatPhpFloat(double n)
    {
        if (double.IsNaN(n)) return "NAN";
        if (double.IsPositiveInfinity(n)) return "INF";
        if (double.IsNegativeInfinity(n)) return "-INF";
        double abs = Math.Abs(n);
        if (abs != 0.0 && (abs < 1e-4 || abs >= 1e14))
        {
            string s = n.ToString("0.#################E+0", CultureInfo.InvariantCulture);
            int eIdx = s.IndexOf('E');
            string mant = s.Substring(0, eIdx);
            string expPart = s.Substring(eIdx + 1);
            if (!mant.Contains('.')) mant += ".0";
            char sign = expPart[0];
            string digits = expPart.Substring(1).TrimStart('0');
            if (digits.Length == 0) digits = "0";
            return mant + "E" + sign + digits;
        }
        string formatted = n.ToString("G17", CultureInfo.InvariantCulture);
        if (formatted.Contains('E') || formatted.Contains('e'))
        {
            formatted = n.ToString("0.#################", CultureInfo.InvariantCulture);
        }
        return formatted.Contains('.') ? formatted : formatted + ".0";
    }

    public static int ParseInt64(string s) =>
        long.TryParse(s.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out long v)
            ? unchecked((int)v)
            : 0;

    public static bool IsInt64String(string s)
    {
        if (string.IsNullOrEmpty(s)) return false;
        int start = s[0] == '-' ? 1 : 0;
        if (start >= s.Length) return false;
        for (int i = start; i < s.Length; i++)
        {
            if (s[i] < '0' || s[i] > '9') return false;
        }
        return long.TryParse(s, NumberStyles.Integer, CultureInfo.InvariantCulture, out _);
    }

    public static string ByteToCharStr(int b) => ((char)(b & 0xFF)).ToString();
}
