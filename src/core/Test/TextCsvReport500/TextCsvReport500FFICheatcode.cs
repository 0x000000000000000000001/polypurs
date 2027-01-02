using System;
using System.Text;

namespace Test.TextCsvReport500FFICheatcode;

public static class FFI
{
    private struct CatStats
    {
        public int CatStart;
        public int CatLen;
        public int Count;
        public int TotalCents;
        public int MaxCents;
    }

    private static string MkCsv(int n)
    {
        string[] cats = { "books", "food", "tech", "home", "music", "games", "tools", "sport" };
        var sb = new StringBuilder(n * 42);
        for (int i = 0; i < n; i++)
        {
            if (i > 0) sb.Append('\n');
            int qty = 1 + (i * 3) % 9;
            int price = 100 + (i * 47 + 19) % 900;
            sb.Append(i).Append(',').Append(cats[i % 8]).Append(',').Append(qty).Append(',').Append(price).Append(',');
            if (i % 5 == 0)
            {
                sb.Append("\"item, ").Append(i).Append('"');
            }
            else
            {
                sb.Append("item_").Append(i);
            }
        }
        return sb.ToString();
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        string csv = MkCsv(n);

        return countObj =>
        {
            int count = (int)countObj;
            int maxLines = count > 0 ? count : 0;
            ReadOnlySpan<char> span = csv.AsSpan();
            int len = span.Length;
            var stats = new CatStats[16];
            int statsCount = 0;

            int p = 0;
            int lines = 0;
            while (p < len && lines < maxLines)
            {
                lines++;
                // field 0: id
                while (p < len && span[p] != ',' && span[p] != '\n') p++;
                if (p < len && span[p] == ',') p++;

                // field 1: cat
                int cs = p;
                while (p < len && span[p] != ',' && span[p] != '\n') p++;
                int clen = p - cs;
                if (p < len && span[p] == ',') p++;

                // field 2: qty
                int qty = 0;
                while (p < len && span[p] >= '0' && span[p] <= '9')
                {
                    qty = qty * 10 + (span[p] - '0');
                    p++;
                }
                while (p < len && span[p] != ',' && span[p] != '\n') p++;
                if (p < len && span[p] == ',') p++;

                // field 3: price
                int price = 0;
                while (p < len && span[p] >= '0' && span[p] <= '9')
                {
                    price = price * 10 + (span[p] - '0');
                    p++;
                }
                while (p < len && span[p] != '\n') p++;
                if (p < len && span[p] == '\n') p++;

                if (clen == 0) continue;

                int amt = qty * price;
                ReadOnlySpan<char> catSpan = span.Slice(cs, clen);
                int found = -1;
                for (int k = 0; k < statsCount; k++)
                {
                    if (stats[k].CatLen == clen &&
                        span.Slice(stats[k].CatStart, clen).SequenceEqual(catSpan))
                    {
                        found = k;
                        break;
                    }
                }
                if (found >= 0)
                {
                    stats[found].Count++;
                    stats[found].TotalCents += amt;
                    if (amt > stats[found].MaxCents) stats[found].MaxCents = amt;
                }
                else
                {
                    if (statsCount == stats.Length) Array.Resize(ref stats, stats.Length * 2);
                    stats[statsCount++] = new CatStats
                    {
                        CatStart = cs,
                        CatLen = clen,
                        Count = 1,
                        TotalCents = amt,
                        MaxCents = amt,
                    };
                }
            }

            // Insertion sort by category name ascending (ordinal)
            for (int i = 1; i < statsCount; i++)
            {
                CatStats cur = stats[i];
                ReadOnlySpan<char> curSpan = span.Slice(cur.CatStart, cur.CatLen);
                int j = i - 1;
                while (j >= 0 && span.Slice(stats[j].CatStart, stats[j].CatLen).SequenceCompareTo(curSpan) > 0)
                {
                    stats[j + 1] = stats[j];
                    j--;
                }
                stats[j + 1] = cur;
            }

            int acc = 0;
            for (int k = 0; k < statsCount; k++)
            {
                acc = (acc * 31 + stats[k].Count * 7 + stats[k].TotalCents + stats[k].MaxCents) % 1000003;
            }
            return acc;
        };
    }
}
