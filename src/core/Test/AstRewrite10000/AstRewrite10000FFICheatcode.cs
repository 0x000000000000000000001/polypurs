// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;

namespace Test.AstRewrite10000FFICheatcode;

public static class FFI
{
    private struct Node
    {
        public int T;
        public int A;
        public int B;
        public int C;

        public Node(int t, int a, int b, int c)
        {
            T = t;
            A = a;
            B = b;
            C = c;
        }
    }

    private static int Build(int n, int seed, List<Node> nodes)
    {
        int id = nodes.Count;
        nodes.Add(default);
        if (n <= 1)
        {
            nodes[id] = seed % 3 == 0 ? new Node(1, seed % 31, -1, -1) : new Node(0, seed % 7, -1, -1);
            return id;
        }
        if (n == 2)
        {
            nodes[id] = new Node(2, Build(1, (seed + 1) % 100003, nodes), -1, -1);
            return id;
        }
        int r = seed % 4;
        if (r == 0)
        {
            int l = (n - 1) >> 1;
            nodes[id] = new Node(3, Build(l, (seed * 3 + 1) % 100003, nodes), Build(n - 1 - l, (seed * 5 + 2) % 100003, nodes), -1);
        }
        else if (r == 1)
        {
            int l = (n - 1) >> 1;
            nodes[id] = new Node(4, Build(l, (seed * 7 + 3) % 100003, nodes), Build(n - 1 - l, (seed * 11 + 4) % 100003, nodes), -1);
        }
        else if (r == 2)
        {
            nodes[id] = new Node(2, Build(n - 1, (seed + 13) % 100003, nodes), -1, -1);
        }
        else
        {
            int a = (n - 1) / 3;
            int b = (n - 1 - a) >> 1;
            nodes[id] = new Node(
                5,
                Build(a, (seed + 1) % 100003, nodes),
                Build(b, (seed + 2) % 100003, nodes),
                Build(n - 1 - a - b, (seed + 3) % 100003, nodes));
        }
        return id;
    }

    public static Func<object, object> MakeAction(int size)
    {
        var srcList = new List<Node>(size);
        int root = Build(size, 17, srcList);
        Node[] src = srcList.ToArray();

        return countObj =>
        {
            _ = (int)countObj;
            var outNodes = new List<Node>(src.Length);

            int Emit(int t, int a, int b, int c)
            {
                int id = outNodes.Count;
                outNodes.Add(new Node(t, a, b, c));
                return id;
            }

            int Rw(int id)
            {
                Node nd = src[id];
                int t = nd.T;
                if (t == 0) return Emit(0, nd.A, -1, -1);
                if (t == 1) return Emit(1, nd.A + 1, -1, -1);
                if (t == 2)
                {
                    int r = Rw(nd.A);
                    Node rn = outNodes[r];
                    if (rn.T == 2) return rn.A;
                    if (rn.T == 0) return Emit(0, (10007 - rn.A) % 10007, -1, -1);
                    return Emit(2, r, -1, -1);
                }
                if (t == 3)
                {
                    int l = Rw(nd.A);
                    int r = Rw(nd.B);
                    Node ln = outNodes[l];
                    Node rn = outNodes[r];
                    if (ln.T == 0 && rn.T == 0) return Emit(0, (ln.A + rn.A) % 10007, -1, -1);
                    if (rn.T == 0 && rn.A == 0) return l;
                    if (ln.T == 0 && ln.A == 0) return r;
                    return Emit(3, l, r, -1);
                }
                if (t == 4)
                {
                    int l = Rw(nd.A);
                    int r = Rw(nd.B);
                    Node ln = outNodes[l];
                    Node rn = outNodes[r];
                    if (ln.T == 0 && rn.T == 0) return Emit(0, (ln.A * rn.A) % 10007, -1, -1);
                    if ((rn.T == 0 && rn.A == 0) || (ln.T == 0 && ln.A == 0)) return Emit(0, 0, -1, -1);
                    if (rn.T == 0 && rn.A == 1) return l;
                    if (ln.T == 0 && ln.A == 1) return r;
                    return Emit(4, l, r, -1);
                }
                int c = Rw(nd.A);
                Node cn = outNodes[c];
                if (cn.T == 0) return cn.A == 0 ? Rw(nd.C) : Rw(nd.B);
                return Emit(5, c, Rw(nd.B), Rw(nd.C));
            }

            int Hash(int id)
            {
                Node nd = outNodes[id];
                return nd.T switch
                {
                    0 => (nd.A * 3 + 1) % 1000003,
                    1 => (nd.A * 5 + 2) % 1000003,
                    2 => (Hash(nd.A) * 7 + 3) % 1000003,
                    3 => (Hash(nd.A) * 11 + Hash(nd.B) * 13 + 5) % 1000003,
                    4 => (Hash(nd.A) * 17 + Hash(nd.B) * 19 + 7) % 1000003,
                    _ => (Hash(nd.A) * 23 + Hash(nd.B) * 29 + Hash(nd.C) * 31 + 11) % 1000003,
                };
            }

            return Hash(Rw(root));
        };
    }
}
