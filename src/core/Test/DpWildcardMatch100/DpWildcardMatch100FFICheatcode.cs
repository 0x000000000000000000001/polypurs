using System;

namespace Test.DpWildcardMatch100FFICheatcode;

public static class FFI
{
    private readonly struct Pair
    {
        public readonly int[] Text;
        public readonly int[] Pat;

        public Pair(int[] text, int[] pat)
        {
            Text = text;
            Pat = pat;
        }
    }

    private static Pair[] BuildPairs(int pairCount)
    {
        var pairs = new Pair[pairCount];
        for (int s = 0; s < pairCount; s++)
        {
            int[] txt = new int[100];
            for (int i = 0; i < 100; i++)
            {
                txt[i] = 2 + (i * 3 + s) % 4;
            }
            int[] pat = new int[66];
            for (int j = 0; j < 66; j++)
            {
                if (j == 65 || j % 11 == 0)
                {
                    pat[j] = 0;
                }
                else if (j % 7 == 0)
                {
                    pat[j] = 1;
                }
                else
                {
                    int bump = (s % 3 == 0 && j == 50) ? 1 : 0;
                    pat[j] = 2 + (j * 3 + s + bump) % 4;
                }
            }
            pairs[s] = new Pair(txt, pat);
        }
        return pairs;
    }

    private static bool WcMatch(int[] t, int[] p)
    {
        int n = t.Length;
        int m = p.Length;
        Span<bool> prev = m < 256 ? stackalloc bool[m + 1] : new bool[m + 1];
        Span<bool> curr = m < 256 ? stackalloc bool[m + 1] : new bool[m + 1];
        prev[0] = true;
        int j = 1;
        while (j <= m && p[j - 1] == 0)
        {
            prev[j] = true;
            j++;
        }
        for (int i = 1; i <= n; i++)
        {
            curr[0] = false;
            int tc = t[i - 1];
            for (int col = 1; col <= m; col++)
            {
                int pc = p[col - 1];
                if (pc == 0)
                {
                    curr[col] = prev[col] || curr[col - 1];
                }
                else if (pc == 1 || pc == tc)
                {
                    curr[col] = prev[col - 1];
                }
                else
                {
                    curr[col] = false;
                }
            }
            Span<bool> tmp = prev;
            prev = curr;
            curr = tmp;
        }
        return prev[m];
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Pair[] pairs = BuildPairs(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < pairs.Length ? count : pairs.Length);
            int acc = 0;
            for (int i = 0; i < k; i++)
            {
                acc = acc * 2 + (WcMatch(pairs[i].Text, pairs[i].Pat) ? 1 : 0);
            }
            return acc;
        };
    }
}
