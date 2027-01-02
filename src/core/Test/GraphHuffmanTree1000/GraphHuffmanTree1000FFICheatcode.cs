using System;
using System.Runtime.CompilerServices;

namespace Test.GraphHuffmanTree1000FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private struct HNode
    {
        public int W;
        public int Sym;
        public int L;
        public int R;
    }

    private static int WSum(ReadOnlySpan<HNode> pool, int idx, int depth)
    {
        HNode n = pool[idx];
        if (n.L < 0)
        {
            return (n.W * depth + n.Sym) % ModVal;
        }
        return (WSum(pool, n.L, depth + 1) + WSum(pool, n.R, depth + 1)) % ModVal;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static void SiftUp(ReadOnlySpan<HNode> pool, Span<int> heap, int idx)
    {
        while (idx > 0)
        {
            int p = (idx - 1) >> 1;
            if (pool[heap[idx]].W < pool[heap[p]].W)
            {
                (heap[idx], heap[p]) = (heap[p], heap[idx]);
                idx = p;
            }
            else
            {
                break;
            }
        }
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static void SiftDown(ReadOnlySpan<HNode> pool, Span<int> heap, int sz, int idx)
    {
        while (true)
        {
            int l = idx * 2 + 1;
            if (l >= sz) break;
            int s = (l + 1 < sz && pool[heap[l + 1]].W < pool[heap[l]].W) ? l + 1 : l;
            if (pool[heap[s]].W < pool[heap[idx]].W)
            {
                (heap[idx], heap[s]) = (heap[s], heap[idx]);
                idx = s;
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
        int[] syms = new int[n0];
        for (int i = 0; i < n0; i++)
        {
            syms[i] = (i * 37 + 11) % 256;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > syms.Length ? syms.Length : count);
            Span<int> freqs = stackalloc int[256];
            freqs.Clear();
            for (int i = 0; i < k; i++)
            {
                freqs[syms[i]]++;
            }

            Span<HNode> pool = stackalloc HNode[512];
            Span<int> heap = stackalloc int[256];
            int np = 0;
            int hsz = 0;
            for (int i = 0; i < 256; i++)
            {
                int f = freqs[i];
                if (f > 0)
                {
                    pool[np] = new HNode { W = f, Sym = i, L = -1, R = -1 };
                    heap[hsz] = np++;
                    SiftUp(pool, heap, hsz);
                    hsz++;
                }
            }

            while (hsz > 1)
            {
                int a = heap[0];
                hsz--;
                heap[0] = heap[hsz];
                if (hsz > 0) SiftDown(pool, heap, hsz, 0);

                int b = heap[0];
                hsz--;
                heap[0] = heap[hsz];
                if (hsz > 0) SiftDown(pool, heap, hsz, 0);

                pool[np] = new HNode { W = pool[a].W + pool[b].W, Sym = -1, L = a, R = b };
                heap[hsz] = np++;
                SiftUp(pool, heap, hsz);
                hsz++;
            }

            int bits = hsz == 1 ? WSum(pool, heap[0], 0) : 0;
            for (int i = 0; i < 256; i++)
            {
                bits = (bits * 3 + freqs[i]) % ModVal;
            }
            return bits;
        };
    }
}
