using System;
using System.Runtime.CompilerServices;

namespace Test.CacheLfu2000FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private struct CacheOp
    {
        public bool IsPut;
        public int K;
        public int V;
    }

    private struct LfuItem
    {
        public int K;
        public int V;
        public int Freq;
        public int Tick;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static uint HashI32(int k)
    {
        uint x = unchecked((uint)k);
        x = unchecked(((x >> 16) ^ x) * 0x45d9f3bu);
        return (x >> 16) ^ x;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static bool LfuLess(LfuItem a, LfuItem b) =>
        a.Freq < b.Freq || (a.Freq == b.Freq && a.Tick < b.Tick);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static void HtSet(ReadOnlySpan<int> htKey, Span<int> htPos, int key, int newPos)
    {
        int s = (int)(HashI32(key) & 511u);
        while (htPos[s] != -1)
        {
            if (htPos[s] >= 0 && htKey[s] == key)
            {
                htPos[s] = newPos;
                break;
            }
            s = (s + 1) & 511;
        }
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static void SiftDown(Span<LfuItem> items, int sz, ReadOnlySpan<int> htKey, Span<int> htPos, int i)
    {
        while (true)
        {
            int l = i * 2 + 1;
            if (l >= sz) break;
            int s = (l + 1 < sz && LfuLess(items[l + 1], items[l])) ? l + 1 : l;
            if (LfuLess(items[s], items[i]))
            {
                (items[i], items[s]) = (items[s], items[i]);
                HtSet(htKey, htPos, items[i].K, i);
                HtSet(htKey, htPos, items[s].K, s);
                i = s;
            }
            else
            {
                break;
            }
        }
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static void SiftUp(Span<LfuItem> items, ReadOnlySpan<int> htKey, Span<int> htPos, int i)
    {
        while (i > 0)
        {
            int p = (i - 1) >> 1;
            if (LfuLess(items[i], items[p]))
            {
                (items[i], items[p]) = (items[p], items[i]);
                HtSet(htKey, htPos, items[i].K, i);
                HtSet(htKey, htPos, items[p].K, p);
                i = p;
            }
            else
            {
                break;
            }
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        CacheOp[] ops = new CacheOp[n0];
        for (int i = 0; i < n0; i++)
        {
            ops[i] = new CacheOp
            {
                IsPut = (i % 3) == 0,
                K = (i * 29 + 7) % 180,
                V = (i * 13 + 3) % 997
            };
        }

        return countObj =>
        {
            int count = (int)countObj;
            int kCount = count < 0 ? 0 : (count > ops.Length ? ops.Length : count);
            Span<LfuItem> items = stackalloc LfuItem[128];
            Span<int> htKey = stackalloc int[512];
            Span<int> htPos = stackalloc int[512];
            htPos.Fill(-1);

            int sz = 0;
            int clk = 0;
            int acc = 0;

            for (int i = 0; i < kCount; i++)
            {
                CacheOp op = ops[i];
                int s = (int)(HashI32(op.K) & 511u);
                int found = -1;
                int firstTomb = -1;
                while (htPos[s] != -1)
                {
                    if (htPos[s] == -2)
                    {
                        if (firstTomb < 0) firstTomb = s;
                    }
                    else if (htKey[s] == op.K)
                    {
                        found = htPos[s];
                        break;
                    }
                    s = (s + 1) & 511;
                }

                if (!op.IsPut)
                {
                    if (found < 0)
                    {
                        acc = (acc * 5 + 1) % ModVal;
                        continue;
                    }
                    acc = (acc * 5 + items[found].V) % ModVal;
                    clk++;
                    items[found].Freq++;
                    items[found].Tick = clk;
                    SiftDown(items, sz, htKey, htPos, found);
                }
                else
                {
                    clk++;
                    if (found >= 0)
                    {
                        items[found].V = op.V;
                        items[found].Freq++;
                        items[found].Tick = clk;
                        SiftDown(items, sz, htKey, htPos, found);
                    }
                    else if (sz >= 128)
                    {
                        HtSet(htKey, htPos, items[0].K, -2);
                        items[0] = new LfuItem { K = op.K, V = op.V, Freq = 1, Tick = clk };
                        int ins = firstTomb >= 0 ? firstTomb : s;
                        htKey[ins] = op.K;
                        htPos[ins] = 0;
                        SiftDown(items, sz, htKey, htPos, 0);
                    }
                    else
                    {
                        int idx = sz++;
                        items[idx] = new LfuItem { K = op.K, V = op.V, Freq = 1, Tick = clk };
                        int ins = firstTomb >= 0 ? firstTomb : s;
                        htKey[ins] = op.K;
                        htPos[ins] = idx;
                        SiftUp(items, htKey, htPos, idx);
                    }
                }
            }
            return acc;
        };
    }
}
