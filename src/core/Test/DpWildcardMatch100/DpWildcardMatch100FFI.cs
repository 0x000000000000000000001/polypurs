using System;
using System.Linq;

namespace Test.DpWildcardMatch100FFI;

public static class FFI
{
    private sealed record Pair(int[] Text, int[] Pat);

    private static Pair[] BuildPairs(int pairCount) =>
        Enumerable.Range(0, pairCount).Select(seed =>
        {
            int[] txt = Enumerable.Range(0, 100)
                .Select(i => 2 + (i * 3 + seed) % 4)
                .ToArray();
            int[] pat = Enumerable.Range(0, 66)
                .Select(j =>
                {
                    if (j == 65 || j % 11 == 0) return 0;
                    if (j % 7 == 0) return 1;
                    int bump = (seed % 3 == 0 && j == 50) ? 1 : 0;
                    return 2 + (j * 3 + seed + bump) % 4;
                })
                .ToArray();
            return new Pair(txt, pat);
        }).ToArray();

    private static bool[] InitRow(int[] pat)
    {
        bool[] row = new bool[pat.Length + 1];
        row[0] = true;
        bool allStars = true;
        for (int i = 0; i < pat.Length; i++)
        {
            allStars = allStars && pat[i] == 0;
            row[i + 1] = allStars;
        }
        return row;
    }

    private static bool[] StepRow(int tc, int[] pat, bool[] prev)
    {
        bool[] row = new bool[pat.Length + 1];
        bool left = false;
        for (int idx = 0; idx < pat.Length; idx++)
        {
            int pc = pat[idx];
            bool ok;
            if (pc == 0)
            {
                ok = prev[idx + 1] || left;
            }
            else if (pc == 1 || pc == tc)
            {
                ok = prev[idx];
            }
            else
            {
                ok = false;
            }
            row[idx + 1] = ok;
            left = ok;
        }
        return row;
    }

    private static bool WildcardMatch(int[] text, int[] pat)
    {
        bool[] finalRow = text.Aggregate(InitRow(pat), (prev, tc) => StepRow(tc, pat, prev));
        return finalRow[pat.Length];
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Pair[] pairs = BuildPairs(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < pairs.Length ? count : pairs.Length);
            return pairs.Take(k).Aggregate(0, (acc, p) =>
                acc * 2 + (WildcardMatch(p.Text, p.Pat) ? 1 : 0));
        };
    }
}
