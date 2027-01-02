using System;
using System.Text;

namespace Test.TextMarkdownRender200FFICheatcode;

public static class FFI
{
    private static readonly byte[] OpenCode = Encoding.ASCII.GetBytes("<code>");
    private static readonly byte[] CloseCode = Encoding.ASCII.GetBytes("</code>");
    private static readonly byte[] OpenStrong = Encoding.ASCII.GetBytes("<strong>");
    private static readonly byte[] CloseStrong = Encoding.ASCII.GetBytes("</strong>");
    private static readonly byte[] OpenH1 = Encoding.ASCII.GetBytes("<h1>");
    private static readonly byte[] CloseH1 = Encoding.ASCII.GetBytes("</h1>");
    private static readonly byte[] OpenH2 = Encoding.ASCII.GetBytes("<h2>");
    private static readonly byte[] CloseH2 = Encoding.ASCII.GetBytes("</h2>");
    private static readonly byte[] OpenH3 = Encoding.ASCII.GetBytes("<h3>");
    private static readonly byte[] CloseH3 = Encoding.ASCII.GetBytes("</h3>");
    private static readonly byte[] OpenLi = Encoding.ASCII.GetBytes("<li>");
    private static readonly byte[] CloseLi = Encoding.ASCII.GetBytes("</li>");
    private static readonly byte[] OpenP = Encoding.ASCII.GetBytes("<p>");
    private static readonly byte[] CloseP = Encoding.ASCII.GetBytes("</p>");

    private static byte[] MkDocBytes(int n)
    {
        var sb = new StringBuilder(n * 48);
        for (int i = 0; i < n; i++)
        {
            if (i > 0) sb.Append('\n');
            switch (i % 5)
            {
                case 0: sb.Append("# Section ").Append(i).Append(" with `code_").Append(i).Append('`'); break;
                case 1: sb.Append("## Sub **bold").Append(i).Append("** item"); break;
                case 2: sb.Append("- bullet `k").Append(i).Append("` and **val").Append(i).Append("**"); break;
                case 3: sb.Append("### Note ").Append(i); break;
                default: sb.Append("Plain text line ").Append(i).Append(" with `inline` and **emphasis** end."); break;
            }
        }
        return Encoding.ASCII.GetBytes(sb.ToString());
    }

    private static void EnsureCapacity(ref byte[] buf, int needed)
    {
        if (needed <= buf.Length) return;
        int next = buf.Length * 2;
        while (next < needed) next *= 2;
        Array.Resize(ref buf, next);
    }

    private static void PushTag(ref byte[] buf, ref int len, byte[] tag)
    {
        EnsureCapacity(ref buf, len + tag.Length);
        Buffer.BlockCopy(tag, 0, buf, len, tag.Length);
        len += tag.Length;
    }

    private static void PushSlice(ref byte[] buf, ref int len, byte[] src, int start, int count)
    {
        if (count <= 0) return;
        EnsureCapacity(ref buf, len + count);
        Buffer.BlockCopy(src, start, buf, len, count);
        len += count;
    }

    private static void RenderInlines(ref byte[] buf, ref int len, byte[] src, int start, int end)
    {
        int i = start;
        while (i < end)
        {
            byte b = src[i];
            if (b == (byte)'`')
            {
                int e = i + 1;
                while (e < end && src[e] != (byte)'`') e++;
                PushTag(ref buf, ref len, OpenCode);
                PushSlice(ref buf, ref len, src, i + 1, e - (i + 1));
                PushTag(ref buf, ref len, CloseCode);
                i = e + 1;
            }
            else if (b == (byte)'*' && i + 1 < end && src[i + 1] == (byte)'*')
            {
                int e = i + 2;
                while (e < end && src[e] != (byte)'*') e++;
                PushTag(ref buf, ref len, OpenStrong);
                PushSlice(ref buf, ref len, src, i + 2, e - (i + 2));
                PushTag(ref buf, ref len, CloseStrong);
                i = e + 2;
            }
            else
            {
                EnsureCapacity(ref buf, len + 1);
                buf[len++] = b;
                i++;
            }
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        byte[] docBytes = MkDocBytes(n);

        return countObj =>
        {
            int count = (int)countObj;
            int maxLines = count > 0 ? count : 0;
            int initCap = maxLines * 80;
            if (initCap < 16384) initCap = 16384;
            var buf = new byte[initCap];
            int len = 0;

            int totalLen = docBytes.Length;
            int p = 0;
            int lines = 0;
            while (p < totalLen && lines < maxLines)
            {
                int ls = p;
                while (p < totalLen && docBytes[p] != (byte)'\n') p++;
                int lineLen = p - ls;
                if (lines > 0)
                {
                    EnsureCapacity(ref buf, len + 1);
                    buf[len++] = (byte)'\n';
                }
                lines++;

                if (lineLen >= 3 && docBytes[ls] == (byte)'#' && docBytes[ls + 1] == (byte)'#' && docBytes[ls + 2] == (byte)'#')
                {
                    PushTag(ref buf, ref len, OpenH3);
                    if (lineLen > 4) RenderInlines(ref buf, ref len, docBytes, ls + 4, p);
                    PushTag(ref buf, ref len, CloseH3);
                }
                else if (lineLen >= 2 && docBytes[ls] == (byte)'#' && docBytes[ls + 1] == (byte)'#')
                {
                    PushTag(ref buf, ref len, OpenH2);
                    if (lineLen > 3) RenderInlines(ref buf, ref len, docBytes, ls + 3, p);
                    PushTag(ref buf, ref len, CloseH2);
                }
                else if (lineLen >= 1 && docBytes[ls] == (byte)'#')
                {
                    PushTag(ref buf, ref len, OpenH1);
                    if (lineLen > 2) RenderInlines(ref buf, ref len, docBytes, ls + 2, p);
                    PushTag(ref buf, ref len, CloseH1);
                }
                else if (lineLen >= 2 && docBytes[ls] == (byte)'-' && docBytes[ls + 1] == (byte)' ')
                {
                    PushTag(ref buf, ref len, OpenLi);
                    RenderInlines(ref buf, ref len, docBytes, ls + 2, p);
                    PushTag(ref buf, ref len, CloseLi);
                }
                else
                {
                    PushTag(ref buf, ref len, OpenP);
                    RenderInlines(ref buf, ref len, docBytes, ls, p);
                    PushTag(ref buf, ref len, CloseP);
                }

                if (p < totalLen && docBytes[p] == (byte)'\n') p++;
            }

            int h = 0;
            for (int i = 0; i < len; i++)
            {
                h = (h * 31 + buf[i]) % 1000003;
            }
            return (len * 13 + h) % 1000003;
        };
    }
}
