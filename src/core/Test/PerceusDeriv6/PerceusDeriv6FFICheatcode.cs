using System;
using System.Runtime.CompilerServices;

namespace Test.PerceusDeriv6FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;
    private const byte TagVal = 0;
    private const byte TagVar = 1;
    private const byte TagAdd = 2;
    private const byte TagMul = 3;
    private const byte TagPow = 4;
    private const byte TagLn = 5;
    private const int None = -1;

    private struct DExpr
    {
        public byte Tag;
        public int Val;
        public int A;
        public int B;
    }

    private sealed class Pool
    {
        public DExpr[] Nodes;
        public int Count;

        public Pool(int capacity)
        {
            Nodes = new DExpr[capacity];
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public int Mk(byte tag, int val, int a, int b)
        {
            if (Count == Nodes.Length)
            {
                Array.Resize(ref Nodes, Nodes.Length * 2);
            }
            int id = Count++;
            ref DExpr node = ref Nodes[id];
            node.Tag = tag;
            node.Val = val;
            node.A = a;
            node.B = b;
            return id;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private static int PsMod(int a)
        {
            int r = a % Mod;
            return r < 0 ? r + Mod : r;
        }

        private static int Pown(int a, int n)
        {
            int acc = 1;
            while (n > 0)
            {
                n--;
                acc = PsMod(unchecked(acc * a));
            }
            return acc;
        }

        public int Add(int a, int b)
        {
            DExpr na = Nodes[a];
            DExpr nb = Nodes[b];
            if (na.Tag == TagVal && nb.Tag == TagVal)
            {
                return Mk(TagVal, PsMod(unchecked(na.Val + nb.Val)), None, None);
            }
            if (na.Tag == TagVal && na.Val == 0) return b;
            if (nb.Tag == TagVal && nb.Val == 0) return a;
            if (nb.Tag == TagVal) return Add(b, a);
            if (na.Tag == TagVal && nb.Tag == TagAdd)
            {
                DExpr nba = Nodes[nb.A];
                if (nba.Tag == TagVal)
                {
                    int s = Mk(TagVal, PsMod(unchecked(na.Val + nba.Val)), None, None);
                    return Add(s, nb.B);
                }
            }
            if (nb.Tag == TagAdd && Nodes[nb.A].Tag == TagVal)
            {
                int inner = Add(a, nb.B);
                return Add(nb.A, inner);
            }
            if (na.Tag == TagAdd)
            {
                int inner = Add(na.B, b);
                return Add(na.A, inner);
            }
            return Mk(TagAdd, 0, a, b);
        }

        public int Mul(int a, int b)
        {
            DExpr na = Nodes[a];
            DExpr nb = Nodes[b];
            if (na.Tag == TagVal && nb.Tag == TagVal)
            {
                return Mk(TagVal, PsMod(unchecked(na.Val * nb.Val)), None, None);
            }
            if ((na.Tag == TagVal && na.Val == 0) || (nb.Tag == TagVal && nb.Val == 0))
            {
                return Mk(TagVal, 0, None, None);
            }
            if (na.Tag == TagVal && na.Val == 1) return b;
            if (nb.Tag == TagVal && nb.Val == 1) return a;
            if (nb.Tag == TagVal) return Mul(b, a);
            if (na.Tag == TagVal && nb.Tag == TagMul)
            {
                DExpr nba = Nodes[nb.A];
                if (nba.Tag == TagVal)
                {
                    int p = Mk(TagVal, PsMod(unchecked(na.Val * nba.Val)), None, None);
                    return Mul(p, nb.B);
                }
            }
            if (nb.Tag == TagMul && Nodes[nb.A].Tag == TagVal)
            {
                int inner = Mul(a, nb.B);
                return Mul(nb.A, inner);
            }
            if (na.Tag == TagMul)
            {
                int inner = Mul(na.B, b);
                return Mul(na.A, inner);
            }
            return Mk(TagMul, 0, a, b);
        }

        public int Pow(int a, int b)
        {
            DExpr na = Nodes[a];
            DExpr nb = Nodes[b];
            if (na.Tag == TagVal && nb.Tag == TagVal)
            {
                return Mk(TagVal, Pown(na.Val, nb.Val), None, None);
            }
            if (nb.Tag == TagVal && nb.Val == 0) return Mk(TagVal, 1, None, None);
            if (nb.Tag == TagVal && nb.Val == 1) return a;
            if (na.Tag == TagVal && na.Val == 0) return Mk(TagVal, 0, None, None);
            return Mk(TagPow, 0, a, b);
        }

        public int Ln(int a)
        {
            DExpr na = Nodes[a];
            if (na.Tag == TagVal && na.Val == 1) return Mk(TagVal, 0, None, None);
            return Mk(TagLn, 0, a, None);
        }

        public int Deriv(int x, int e)
        {
            DExpr ne = Nodes[e];
            switch (ne.Tag)
            {
                case TagVal:
                    return Mk(TagVal, 0, None, None);
                case TagVar:
                    return Mk(TagVal, ne.Val == x ? 1 : 0, None, None);
                case TagAdd:
                {
                    int da = Deriv(x, ne.A);
                    int db = Deriv(x, ne.B);
                    return Add(da, db);
                }
                case TagMul:
                {
                    int db = Deriv(x, ne.B);
                    int t1 = Mul(ne.A, db);
                    int da = Deriv(x, ne.A);
                    int t2 = Mul(ne.B, da);
                    return Add(t1, t2);
                }
                case TagPow:
                {
                    int p = Pow(ne.A, ne.B);
                    int da = Deriv(x, ne.A);
                    int bda = Mul(ne.B, da);
                    int neg1 = Mk(TagVal, -1, None, None);
                    int inv = Pow(ne.A, neg1);
                    int term1 = Mul(bda, inv);
                    int lna = Ln(ne.A);
                    int db = Deriv(x, ne.B);
                    int term2 = Mul(lna, db);
                    int sum = Add(term1, term2);
                    return Mul(p, sum);
                }
                default:
                {
                    int da = Deriv(x, ne.A);
                    int neg1 = Mk(TagVal, -1, None, None);
                    int inv = Pow(ne.A, neg1);
                    return Mul(da, inv);
                }
            }
        }

        public int CountNodes(int e)
        {
            DExpr ne = Nodes[e];
            if (ne.Tag <= TagVar) return 1;
            if (ne.Tag == TagLn) return 1 + CountNodes(ne.A);
            return 1 + CountNodes(ne.A) + CountNodes(ne.B);
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n <= 0) return 0;

            var pool = new Pool(200000);
            int v1 = pool.Mk(TagVar, 1, None, None);
            int v2 = pool.Mk(TagVar, 1, None, None);
            int e = pool.Mk(TagPow, 0, v1, v2);
            int acc = 0;
            for (int i = 0; i < n; i++)
            {
                e = pool.Deriv(1, e);
                acc = (acc * 31 + pool.CountNodes(e)) % Mod;
            }
            return acc;
        };
    }
}
