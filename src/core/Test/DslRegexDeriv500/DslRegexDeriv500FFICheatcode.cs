using System;
using System.Runtime.CompilerServices;
using System.Text;

namespace Test.DslRegexDeriv500FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;
    private const byte RxEmpty = 0;
    private const byte RxEps = 1;
    private const byte RxLit = 2;
    private const byte RxAlt = 3;
    private const byte RxSeq = 4;
    private const byte RxStar = 5;
    private const int None = -1;

    private struct Rx
    {
        public byte Tag;
        public byte Ch;
        public int A;
        public int B;
    }

    private sealed class Pool
    {
        public Rx[] Nodes;
        public int Count;

        public Pool(int capacity)
        {
            Nodes = new Rx[capacity];
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public int Mk(byte tag, byte ch, int a, int b)
        {
            if (Count == Nodes.Length)
            {
                Array.Resize(ref Nodes, Nodes.Length * 2);
            }
            int id = Count++;
            ref Rx node = ref Nodes[id];
            node.Tag = tag;
            node.Ch = ch;
            node.A = a;
            node.B = b;
            return id;
        }

        public bool Eq(int x, int y)
        {
            if (x == y) return true;
            Rx nx = Nodes[x];
            Rx ny = Nodes[y];
            if (nx.Tag != ny.Tag) return false;
            switch (nx.Tag)
            {
                case RxEmpty:
                case RxEps:
                    return true;
                case RxLit:
                    return nx.Ch == ny.Ch;
                case RxStar:
                    return Eq(nx.A, ny.A);
                default:
                    return Eq(nx.A, ny.A) && Eq(nx.B, ny.B);
            }
        }

        public bool Nullable(int r)
        {
            Rx nr = Nodes[r];
            switch (nr.Tag)
            {
                case RxEmpty:
                case RxLit:
                    return false;
                case RxEps:
                case RxStar:
                    return true;
                case RxAlt:
                    return Nullable(nr.A) || Nullable(nr.B);
                default:
                    return Nullable(nr.A) && Nullable(nr.B);
            }
        }

        public int Alt(int a, int b)
        {
            if (Nodes[a].Tag == RxEmpty) return b;
            if (Nodes[b].Tag == RxEmpty) return a;
            return Eq(a, b) ? a : Mk(RxAlt, 0, a, b);
        }

        public int Seq(int a, int b)
        {
            byte ta = Nodes[a].Tag;
            byte tb = Nodes[b].Tag;
            if (ta == RxEmpty || tb == RxEmpty) return Mk(RxEmpty, 0, None, None);
            if (ta == RxEps) return b;
            if (tb == RxEps) return a;
            return Mk(RxSeq, 0, a, b);
        }

        public int Deriv(byte c, int r)
        {
            Rx nr = Nodes[r];
            switch (nr.Tag)
            {
                case RxEmpty:
                case RxEps:
                    return Mk(RxEmpty, 0, None, None);
                case RxLit:
                    return nr.Ch == c ? Mk(RxEps, 0, None, None) : Mk(RxEmpty, 0, None, None);
                case RxAlt:
                {
                    int da = Deriv(c, nr.A);
                    int db = Deriv(c, nr.B);
                    return Alt(da, db);
                }
                case RxSeq:
                {
                    int da = Deriv(c, nr.A);
                    int s = Seq(da, nr.B);
                    if (Nullable(nr.A))
                    {
                        int db = Deriv(c, nr.B);
                        return Alt(s, db);
                    }
                    return s;
                }
                default:
                {
                    int da = Deriv(c, nr.A);
                    return Seq(da, r);
                }
            }
        }
    }

    private static byte[][] BuildSamples(int n)
    {
        string[] bodies =
        {
            "aababbaaba",
            "bbbaabaaab",
            "abababbbaa",
            "aaaaaaaaab",
            "bababababb"
        };
        byte[][] outArr = new byte[n][];
        for (int i = 0; i < n; i++)
        {
            string body = bodies[i % 5];
            string s = (i & 1) == 0 ? body + "ab" : "ba" + body;
            outArr[i] = Encoding.ASCII.GetBytes(s);
        }
        return outArr;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        byte[][] samples = BuildSamples(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < samples.Length ? count : samples.Length);
            var pool = new Pool(4096);
            int acc = 0;
            for (int i = 0; i < k; i++)
            {
                pool.Count = 0;
                int la = pool.Mk(RxLit, (byte)'a', None, None);
                int lb = pool.Mk(RxLit, (byte)'b', None, None);
                int altAb = pool.Mk(RxAlt, 0, la, lb);
                int ab = pool.Mk(RxStar, 0, altAb, None);
                int lb2 = pool.Mk(RxLit, (byte)'b', None, None);
                int s3 = pool.Mk(RxSeq, 0, lb2, ab);
                int lb1 = pool.Mk(RxLit, (byte)'b', None, None);
                int s2 = pool.Mk(RxSeq, 0, lb1, s3);
                int la1 = pool.Mk(RxLit, (byte)'a', None, None);
                int s1 = pool.Mk(RxSeq, 0, la1, s2);
                int cur = pool.Mk(RxSeq, 0, ab, s1);

                byte[] sample = samples[i];
                for (int j = 0; j < sample.Length; j++)
                {
                    if (pool.Nodes[cur].Tag == RxEmpty) break;
                    cur = pool.Deriv(sample[j], cur);
                }
                bool ok = pool.Nodes[cur].Tag != RxEmpty && pool.Nullable(cur);
                acc = (acc * 3 + (ok ? 1 : 0)) % Mod;
            }
            return acc;
        };
    }
}
