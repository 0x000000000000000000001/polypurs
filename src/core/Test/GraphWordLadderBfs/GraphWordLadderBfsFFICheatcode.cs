using System;
using System.Collections.Generic;
using System.Runtime.CompilerServices;

namespace Test.GraphWordLadderBfsFFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;
    private static readonly byte[] Alphabet = { (byte)'a', (byte)'b', (byte)'c', (byte)'d' };

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static uint HashWord4(uint w)
    {
        uint h = 2166136261u;
        h ^= (w >> 24) & 0xFFu;
        h = unchecked(h * 16777619u);
        h ^= (w >> 16) & 0xFFu;
        h = unchecked(h * 16777619u);
        h ^= (w >> 8) & 0xFFu;
        h = unchecked(h * 16777619u);
        h ^= w & 0xFFu;
        h = unchecked(h * 16777619u);
        return h;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size <= 0 ? 256 : size;
        var list = new List<uint>(200);
        for (int i = 0; i < n0; i++)
        {
            if ((i * 7 + 3) % 10 < 7 || i == 0 || i == n0 - 1)
            {
                uint c0 = Alphabet[(i / 64) & 3];
                uint c1 = Alphabet[(i / 16) & 3];
                uint c2 = Alphabet[(i / 4) & 3];
                uint c3 = Alphabet[i & 3];
                list.Add((c0 << 24) | (c1 << 16) | (c2 << 8) | c3);
            }
        }
        uint[] words = list.ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            int nw = count > 0 ? Math.Min(count, words.Length) : words.Length;
            if (nw == 0) return 0;

            Span<int> htIdx = stackalloc int[512];
            htIdx.Fill(-1);
            Span<int> dist = stackalloc int[256];
            dist.Fill(-1);

            for (int i = 0; i < nw; i++)
            {
                int slot = (int)(HashWord4(words[i]) & 511u);
                while (htIdx[slot] != -1)
                {
                    slot = (slot + 1) & 511;
                }
                htIdx[slot] = i;
            }

            Span<int> q = stackalloc int[256];
            int qh = 0;
            int qt = 0;
            dist[0] = 0;
            q[qt++] = 0;

            while (qh < qt)
            {
                int u = q[qh++];
                uint baseWord = words[u];
                int nextD = dist[u] + 1;
                for (int pos = 0; pos < 4; pos++)
                {
                    int shift = (3 - pos) * 8;
                    uint orig = (baseWord >> shift) & 0xFFu;
                    uint cleared = baseWord & ~(0xFFu << shift);
                    for (int a = 0; a < 4; a++)
                    {
                        uint ch = Alphabet[a];
                        if (ch == orig) continue;
                        uint cand = cleared | (ch << shift);
                        int slot = (int)(HashWord4(cand) & 511u);
                        while (htIdx[slot] != -1)
                        {
                            int v = htIdx[slot];
                            if (words[v] == cand)
                            {
                                if (dist[v] < 0)
                                {
                                    dist[v] = nextD;
                                    q[qt++] = v;
                                }
                                break;
                            }
                            slot = (slot + 1) & 511;
                        }
                    }
                }
            }

            int total = 0;
            for (int i = 0; i < nw; i++)
            {
                int d = dist[i];
                if (d >= 0)
                {
                    total = (total * 31 + d + 1) % ModVal;
                }
            }
            return total;
        };
    }
}
