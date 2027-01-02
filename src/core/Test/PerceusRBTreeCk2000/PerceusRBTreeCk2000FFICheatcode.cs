using System;
using System.Runtime.CompilerServices;

namespace Test.PerceusRBTreeCk2000FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;
    private const int None = -1;
    private const byte Red = 0;
    private const byte Black = 1;

    private struct RBNode
    {
        public byte Color;
        public int Key;
        public int Val;
        public int Left;
        public int Right;
    }

    private sealed class Arena
    {
        public RBNode[] Nodes;
        public int Count;

        public Arena(int capacity)
        {
            Nodes = new RBNode[capacity];
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public int Alloc(byte color, int left, int key, int val, int right)
        {
            if (Count == Nodes.Length)
            {
                Array.Resize(ref Nodes, Nodes.Length * 2);
            }
            int idx = Count++;
            ref RBNode node = ref Nodes[idx];
            node.Color = color;
            node.Key = key;
            node.Val = val;
            node.Left = left;
            node.Right = right;
            return idx;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public bool IsRed(int t) => t != None && Nodes[t].Color == Red;

        public int Balance1(int kv, int vv, int t, int x)
        {
            if (x == None) return None;
            RBNode xn = Nodes[x];
            if (xn.Left != None && Nodes[xn.Left].Color == Red)
            {
                RBNode ll = Nodes[xn.Left];
                int l = Alloc(Black, ll.Left, ll.Key, ll.Val, ll.Right);
                int r = Alloc(Black, xn.Right, kv, vv, t);
                return Alloc(Red, l, xn.Key, xn.Val, r);
            }
            if (xn.Right != None && Nodes[xn.Right].Color == Red)
            {
                RBNode lr = Nodes[xn.Right];
                int l = Alloc(Black, xn.Left, xn.Key, xn.Val, lr.Left);
                int r = Alloc(Black, lr.Right, kv, vv, t);
                return Alloc(Red, l, lr.Key, lr.Val, r);
            }
            int nl = Alloc(Red, xn.Left, xn.Key, xn.Val, xn.Right);
            return Alloc(Black, nl, kv, vv, t);
        }

        public int Balance2(int t, int kv, int vv, int x)
        {
            if (x == None) return None;
            RBNode xn = Nodes[x];
            if (xn.Left != None && Nodes[xn.Left].Color == Red)
            {
                RBNode rl = Nodes[xn.Left];
                int l = Alloc(Black, t, kv, vv, rl.Left);
                int r = Alloc(Black, rl.Right, xn.Key, xn.Val, xn.Right);
                return Alloc(Red, l, rl.Key, rl.Val, r);
            }
            if (xn.Right != None && Nodes[xn.Right].Color == Red)
            {
                RBNode rr = Nodes[xn.Right];
                int l = Alloc(Black, t, kv, vv, xn.Left);
                int r = Alloc(Black, rr.Left, rr.Key, rr.Val, rr.Right);
                return Alloc(Red, l, xn.Key, xn.Val, r);
            }
            int nr = Alloc(Red, xn.Left, xn.Key, xn.Val, xn.Right);
            return Alloc(Black, t, kv, vv, nr);
        }

        public int Ins(int t, int kx, int vx)
        {
            if (t == None)
            {
                return Alloc(Red, None, kx, vx, None);
            }
            RBNode tn = Nodes[t];
            if (tn.Color == Red)
            {
                if (kx < tn.Key)
                {
                    int nl = Ins(tn.Left, kx, vx);
                    return Alloc(Red, nl, tn.Key, tn.Val, tn.Right);
                }
                if (tn.Key < kx)
                {
                    int nr = Ins(tn.Right, kx, vx);
                    return Alloc(Red, tn.Left, tn.Key, tn.Val, nr);
                }
                return Alloc(Red, tn.Left, kx, vx, tn.Right);
            }
            if (kx < tn.Key)
            {
                int nl = Ins(tn.Left, kx, vx);
                if (IsRed(tn.Left))
                {
                    return Balance1(tn.Key, tn.Val, tn.Right, nl);
                }
                return Alloc(Black, nl, tn.Key, tn.Val, tn.Right);
            }
            if (tn.Key < kx)
            {
                int nr = Ins(tn.Right, kx, vx);
                if (IsRed(tn.Right))
                {
                    return Balance2(tn.Left, tn.Key, tn.Val, nr);
                }
                return Alloc(Black, tn.Left, tn.Key, tn.Val, nr);
            }
            return Alloc(Black, tn.Left, kx, vx, tn.Right);
        }

        public int Insert(int t, int k, int v)
        {
            int res = Ins(t, k, v);
            if (IsRed(t) && res != None)
            {
                RBNode rn = Nodes[res];
                return Alloc(Black, rn.Left, rn.Key, rn.Val, rn.Right);
            }
            return res;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public int Find(int t, int k)
        {
            RBNode[] nodes = Nodes;
            while (t != None)
            {
                ref RBNode tn = ref nodes[t];
                if (k < tn.Key) t = tn.Left;
                else if (tn.Key < k) t = tn.Right;
                else return tn.Val;
            }
            return 0;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n <= 0) return 0;

            int cap = n * 28;
            if (cap < 1024) cap = 1024;
            var arena = new Arena(cap);
            int[] snaps = new int[n / 5 + 2];
            int snapCount = 0;

            int t = None;
            for (int i = 0; i < n; i++)
            {
                int key = (i * 37 + 13) % n;
                t = arena.Insert(t, key, (i * 7 + 1) % 997);
                if (i % 5 == 0)
                {
                    snaps[snapCount++] = t;
                }
            }
            snaps[snapCount++] = t;

            int total = 0;
            for (int s = snapCount - 1; s >= 0; s--)
            {
                int snap = snaps[s];
                int acc = 0;
                for (int i = 12; i >= 1; i--)
                {
                    acc = (acc + arena.Find(snap, (i * 167) % 2000)) % Mod;
                }
                total = (total * 3 + acc) % Mod;
            }
            return total;
        };
    }
}
