using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.TextMarkdownRender200FFI;

public static class FFI
{
    private abstract record Inline;
    private sealed record Plain(string Text) : Inline;
    private sealed record Code(string Text) : Inline;
    private sealed record Bold(string Text) : Inline;

    private abstract record Block;
    private sealed record Heading(int Level, Inline[] Inlines) : Block;
    private sealed record ListItem(Inline[] Inlines) : Block;
    private sealed record Paragraph(Inline[] Inlines) : Block;

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static List<Inline> Flush(string buf, List<Inline> acc)
    {
        if (buf.Length > 0) acc.Add(new Plain(buf));
        return acc;
    }

    private static int FindChar(string s, char ch, int start)
    {
        int idx = s.IndexOf(ch, start);
        return idx < 0 ? s.Length : idx;
    }

    private static Inline[] ParseInlines(string s)
    {
        int n = s.Length;
        List<Inline> Go(int i, string buf, List<Inline> acc)
        {
            if (i >= n) return Flush(buf, acc);
            char c = s[i];
            if (c == '`')
            {
                int end = FindChar(s, '`', i + 1);
                List<Inline> nextAcc = Flush(buf, acc);
                int sliceEnd = end < n ? end : n;
                int sliceStart = (i + 1) < sliceEnd ? (i + 1) : sliceEnd;
                nextAcc.Add(new Code(s.Substring(sliceStart, sliceEnd - sliceStart)));
                return Go(end + 1, "", nextAcc);
            }
            if (c == '*' && i + 1 < n && s[i + 1] == '*')
            {
                int end = FindChar(s, '*', i + 2);
                List<Inline> nextAcc = Flush(buf, acc);
                int sliceEnd = end < n ? end : n;
                int sliceStart = (i + 2) < sliceEnd ? (i + 2) : sliceEnd;
                nextAcc.Add(new Bold(s.Substring(sliceStart, sliceEnd - sliceStart)));
                return Go(end + 2, "", nextAcc);
            }
            return Go(i + 1, buf + c, acc);
        }
        return Go(0, "", new List<Inline>()).ToArray();
    }

    private static string Drop(int k, string s) =>
        k >= s.Length ? "" : s.Substring(k);

    private static Block ParseLine(string line)
    {
        if (line.StartsWith("###", StringComparison.Ordinal)) return new Heading(3, ParseInlines(Drop(4, line)));
        if (line.StartsWith("##", StringComparison.Ordinal)) return new Heading(2, ParseInlines(Drop(3, line)));
        if (line.StartsWith("#", StringComparison.Ordinal)) return new Heading(1, ParseInlines(Drop(2, line)));
        if (line.StartsWith("- ", StringComparison.Ordinal)) return new ListItem(ParseInlines(Drop(2, line)));
        return new Paragraph(ParseInlines(line));
    }

    private static string RenderInline(Inline inl) => inl switch
    {
        Plain p => p.Text,
        Code c => "<code>" + c.Text + "</code>",
        Bold b => "<strong>" + b.Text + "</strong>",
        _ => "",
    };

    private static string RenderBlock(Block blk) => blk switch
    {
        Heading h => "<h" + h.Level + ">" + string.Concat(h.Inlines.Select(RenderInline)) + "</h" + h.Level + ">",
        ListItem li => "<li>" + string.Concat(li.Inlines.Select(RenderInline)) + "</li>",
        Paragraph p => "<p>" + string.Concat(p.Inlines.Select(RenderInline)) + "</p>",
        _ => "",
    };

    private static int HashStr(string s) =>
        s.Aggregate(0, (acc, c) => Mod(acc * 31 + c, 1000003));

    private static string MkDoc(int n) =>
        string.Join("\n", Enumerable.Range(0, n).Select(i => (i % 5) switch
        {
            0 => "# Section " + i + " with `code_" + i + "`",
            1 => "## Sub **bold" + i + "** item",
            2 => "- bullet `k" + i + "` and **val" + i + "**",
            3 => "### Note " + i,
            _ => "Plain text line " + i + " with `inline` and **emphasis** end.",
        }));

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        string doc = MkDoc(n);

        return countObj =>
        {
            int count = (int)countObj;
            int maxLines = count > 0 ? count : 0;
            string html = string.Join("\n", doc.Split('\n').Take(maxLines).Select(line => RenderBlock(ParseLine(line))));
            return Mod(html.Length * 13 + HashStr(html), 1000003);
        };
    }
}
