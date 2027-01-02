using System;
using System.Runtime.CompilerServices;

namespace Test.CacheLru2000FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private struct CacheOp
    {
        public bool IsPut;
        public int K;
        public int V;
    }

    private struct LruNode
    {
        public int K;
        public int V;
        public int Prev;
        public int Next;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static uint HashI32(int k)
    {
        uint x = unchecked((uint)k);
        x = unchecked(((x >> 16) ^ x) * 0x45d9f3bu);
        return (x >> 16) ^ x;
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
                K = (i * 37 + 13) % 192,
                V = (i * 11 + 5) % 997
            };
        }

        return countObj =>
        {
            int count = (int)countObj;
            int kCount = count < 0 ? 0 : (count > ops.Length ? ops.Length : count);
            Span<LruNode> nodes = stackalloc LruNode[128];
            Span<int> htKey = stackalloc int[512];
            Span<int> htNode = stackalloc int[512];
            htNode.Fill(-1);

            int head = -1;
            int tail = -1;
            int sz = 0;
            int acc = 0;

            for (int i = 0; i < kCount; i++)
            {
                CacheOp op = ops[i];
                int s = (int)(HashI32(op.K) & 511u);
                int found = -1;
                int firstTomb = -1;
                while (htNode[s] != -1)
                {
                    if (htNode[s] == -2)
                    {
                        if (firstTomb < 0) firstTomb = s;
                    }
                    else if (htKey[s] == op.K)
                    {
                        found = htNode[s];
                        break;
                    }
                    s = (s + 1) & 511;
                }

                if (!op.IsPut)
                {
                    if (found < 0)
                    {
                        acc = (acc * 3 + 1) % ModVal;
                        continue;
                    }
                    acc = (acc * 3 + nodes[found].V) % ModVal;
                    if (found != head)
                    {
                        int prev = nodes[found].Prev;
                        int next = nodes[found].Next;
                        if (prev >= 0) nodes[prev].Next = next;
                        if (next >= 0) nodes[next].Prev = prev;
                        if (found == tail) tail = prev;
                        nodes[found].Prev = -1;
                        nodes[found].Next = head;
                        if (head >= 0) nodes[head].Prev = found;
                        head = found;
                    }
                }
                else if (found >= 0)
                {
                    nodes[found].V = op.V;
                    if (found != head)
                    {
                        int prev = nodes[found].Prev;
                        int next = nodes[found].Next;
                        if (prev >= 0) nodes[prev].Next = next;
                        if (next >= 0) nodes[next].Prev = prev;
                        if (found == tail) tail = prev;
                        nodes[found].Prev = -1;
                        nodes[found].Next = head;
                        if (head >= 0) nodes[head].Prev = found;
                        head = found;
                    }
                }
                else
                {
                    int idx;
                    if (sz < 128)
                    {
                        idx = sz++;
                    }
                    else
                    {
                        idx = tail;
                        int es = (int)(HashI32(nodes[idx].K) & 511u);
                        while (htNode[es] != -1)
                        {
                            if (htNode[es] == idx)
                            {
                                htNode[es] = -2;
                                break;
                            }
                            es = (es + 1) & 511;
                        }
                        tail = nodes[idx].Prev;
                        if (tail >= 0) nodes[tail].Next = -1;
                        else head = -1;
                    }
                    nodes[idx] = new LruNode { K = op.K, V = op.V, Prev = -1, Next = head };
                    if (head >= 0) nodes[head].Prev = idx;
                    else tail = idx;
                    head = idx;

                    int ins = firstTomb >= 0 ? firstTomb : s;
                    htKey[ins] = op.K;
                    htNode[ins] = idx;
                }
            }
            return acc;
        };
    }
}
