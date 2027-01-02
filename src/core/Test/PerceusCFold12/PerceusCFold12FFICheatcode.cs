using System;
using System.Runtime.CompilerServices;

namespace Test.PerceusCFold12FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;
    private const byte TagVar = 0;
    private const byte TagVal = 1;
    private const byte TagAdd = 2;
    private const byte TagMul = 3;
    private const int None = -1;

    private struct CFExpr
    {
        public byte Tag;
        public int Val;
        public int L;
        public int R;
    }

    private sealed class Pool
    {
        public CFExpr[] Nodes;
        public int Count;

        public Pool(int capacity)
        {
            Nodes = new CFExpr[capacity];
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public int Mk(byte tag, int val, int l, int r)
        {
            if (Count == Nodes.Length)
            {
                Array.Resize(ref Nodes, Nodes.Length * 2);
            }
            int id = Count++;
            ref CFExpr node = ref Nodes[id];
            node.Tag = tag;
            node.Val = val;
            node.L = l;
            node.R = r;
            return id;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private static int PsMod(int a)
        {
            int r = a % Mod;
            return r < 0 ? r + Mod : r;
        }

        public int Build(int n, int v)
        {
            if (n <= 0)
            {
                return v == 0 ? Mk(TagVar, 1, None, None) : Mk(TagVal, v, None, None);
            }
            int l = Build(n - 1, v + 1);
            int r = Build(n - 1, v > 1 ? v - 1 : 0);
            return Mk(TagAdd, 0, l, r);
        }

        public int AppendAdd(int e1, int e2)
        {
            CFExpr n1 = Nodes[e1];
            if (n1.Tag == TagAdd)
            {
                int nr = AppendAdd(n1.R, e2);
                return Mk(TagAdd, 0, n1.L, nr);
            }
            return Mk(TagAdd, 0, e1, e2);
        }

        public int AppendMul(int e1, int e2)
        {
            CFExpr n1 = Nodes[e1];
            if (n1.Tag == TagMul)
            {
                int nr = AppendMul(n1.R, e2);
                return Mk(TagMul, 0, n1.L, nr);
            }
            return Mk(TagMul, 0, e1, e2);
        }

        public int Reassoc(int e)
        {
            CFExpr ne = Nodes[e];
            if (ne.Tag == TagAdd)
            {
                int rl = Reassoc(ne.L);
                int rr = Reassoc(ne.R);
                return AppendAdd(rl, rr);
            }
            if (ne.Tag == TagMul)
            {
                int rl = Reassoc(ne.L);
                int rr = Reassoc(ne.R);
                return AppendMul(rl, rr);
            }
            return e;
        }

        public int Fold(int e)
        {
            CFExpr ne = Nodes[e];
            if (ne.Tag == TagAdd)
            {
                int a = Fold(ne.L);
                int b = Fold(ne.R);
                CFExpr na = Nodes[a];
                CFExpr nb = Nodes[b];
                if (na.Tag == TagVal && nb.Tag == TagVal)
                {
                    return Mk(TagVal, PsMod(unchecked(na.Val + nb.Val)), None, None);
                }
                if (na.Tag == TagVal && nb.Tag == TagAdd)
                {
                    CFExpr nbr = Nodes[nb.R];
                    if (nbr.Tag == TagVal)
                    {
                        int v = Mk(TagVal, PsMod(unchecked(na.Val + nbr.Val)), None, None);
                        return Mk(TagAdd, 0, v, nb.L);
                    }
                    CFExpr nbl = Nodes[nb.L];
                    if (nbl.Tag == TagVal)
                    {
                        int v = Mk(TagVal, PsMod(unchecked(na.Val + nbl.Val)), None, None);
                        return Mk(TagAdd, 0, v, nb.R);
                    }
                }
                return Mk(TagAdd, 0, a, b);
            }
            if (ne.Tag == TagMul)
            {
                int a = Fold(ne.L);
                int b = Fold(ne.R);
                CFExpr na = Nodes[a];
                CFExpr nb = Nodes[b];
                if (na.Tag == TagVal && nb.Tag == TagVal)
                {
                    return Mk(TagVal, PsMod(unchecked(na.Val * nb.Val)), None, None);
                }
                if (na.Tag == TagVal && nb.Tag == TagMul)
                {
                    CFExpr nbr = Nodes[nb.R];
                    if (nbr.Tag == TagVal)
                    {
                        int v = Mk(TagVal, PsMod(unchecked(na.Val * nbr.Val)), None, None);
                        return Mk(TagMul, 0, v, nb.L);
                    }
                    CFExpr nbl = Nodes[nb.L];
                    if (nbl.Tag == TagVal)
                    {
                        int v = Mk(TagVal, PsMod(unchecked(na.Val * nbl.Val)), None, None);
                        return Mk(TagMul, 0, v, nb.R);
                    }
                }
                return Mk(TagMul, 0, a, b);
            }
            return e;
        }

        public int Eval(int e)
        {
            CFExpr ne = Nodes[e];
            switch (ne.Tag)
            {
                case TagVar:
                    return 0;
                case TagVal:
                    return ne.Val;
                case TagAdd:
                    return PsMod(unchecked(Eval(ne.L) + Eval(ne.R)));
                default:
                    return PsMod(unchecked(Eval(ne.L) * Eval(ne.R)));
            }
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n < 0) n = 0;
            var pool = new Pool(100000);
            int e = pool.Build(n, 1);
            int v1 = pool.Eval(e);
            int re = pool.Reassoc(e);
            int f = pool.Fold(re);
            int v2 = pool.Eval(f);
            return (v1 * 3 + v2) % Mod;
        };
    }
}
