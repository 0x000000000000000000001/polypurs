using System;
using System.Linq;

namespace Test.DpMatrixChain40FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private enum Color { Red, Black }

    private abstract record RBMap;
    private sealed record Leaf : RBMap;
    private sealed record Node(Color Color, RBMap Left, int Key, int Val, RBMap Right) : RBMap;

    private static readonly RBMap EmptyLeaf = new Leaf();

    private static RBMap Balance(Color c, RBMap l, int k, int v, RBMap r)
    {
        if (c == Color.Black)
        {
            if (l is Node(Color.Red, Node(Color.Red, RBMap a, int xk, int xv, RBMap b), int lk, int lv, RBMap lr))
            {
                return new Node(
                    Color.Red,
                    new Node(Color.Black, a, xk, xv, b),
                    lk,
                    lv,
                    new Node(Color.Black, lr, k, v, r));
            }
            if (l is Node(Color.Red, RBMap ll, int lk2, int lv2, Node(Color.Red, RBMap b2, int yk, int yv, RBMap cTree)))
            {
                return new Node(
                    Color.Red,
                    new Node(Color.Black, ll, lk2, lv2, b2),
                    yk,
                    yv,
                    new Node(Color.Black, cTree, k, v, r));
            }
            if (r is Node(Color.Red, Node(Color.Red, RBMap b3, int yk2, int yv2, RBMap cTree2), int rk, int rv, RBMap rr))
            {
                return new Node(
                    Color.Red,
                    new Node(Color.Black, l, k, v, b3),
                    yk2,
                    yv2,
                    new Node(Color.Black, cTree2, rk, rv, rr));
            }
            if (r is Node(Color.Red, RBMap rl, int rk2, int rv2, Node(Color.Red, RBMap cTree3, int zk, int zv, RBMap d)))
            {
                return new Node(
                    Color.Red,
                    new Node(Color.Black, l, k, v, rl),
                    rk2,
                    rv2,
                    new Node(Color.Black, cTree3, zk, zv, d));
            }
        }
        return new Node(c, l, k, v, r);
    }

    private static RBMap Ins(RBMap t, int k, int v)
    {
        if (t is Node n)
        {
            if (k < n.Key) return Balance(n.Color, Ins(n.Left, k, v), n.Key, n.Val, n.Right);
            if (k > n.Key) return Balance(n.Color, n.Left, n.Key, n.Val, Ins(n.Right, k, v));
            return new Node(n.Color, n.Left, k, v, n.Right);
        }
        return new Node(Color.Red, EmptyLeaf, k, v, EmptyLeaf);
    }

    private static RBMap MapInsert(RBMap t, int k, int v)
    {
        RBMap res = Ins(t, k, v);
        return res is Node n ? new Node(Color.Black, n.Left, n.Key, n.Val, n.Right) : res;
    }

    private static int MapGet(RBMap t, int k)
    {
        while (t is Node n)
        {
            if (k < n.Key) t = n.Left;
            else if (k > n.Key) t = n.Right;
            else return n.Val;
        }
        return 0;
    }

    private static int[] BuildDims(int n) =>
        Enumerable.Range(0, n + 1).Select(i => 5 + (i * 17 + 11) % 43).ToArray();

    public static Func<object, object> MakeAction(int size)
    {
        int len = size > 0 ? size : 0;
        int[] dims = BuildDims(len);

        return countObj =>
        {
            int count = (int)countObj;
            int maxN = dims.Length > 0 ? dims.Length - 1 : 0;
            int n = count < 0 ? 0 : (count < maxN ? count : maxN);
            if (n <= 1) return 0;

            RBMap dp = Enumerable.Range(2, n - 1).Aggregate(EmptyLeaf, (dpLen, chainLen) =>
                Enumerable.Range(0, n - chainLen + 1).Aggregate(dpLen, (dpI, i) =>
                {
                    int j = i + chainLen - 1;
                    int best = Enumerable.Range(i, j - i).Aggregate(1000000000, (acc, k) =>
                    {
                        int leftCost = i == k ? 0 : MapGet(dpI, i * n + k);
                        int rightCost = k + 1 == j ? 0 : MapGet(dpI, (k + 1) * n + j);
                        int cost = leftCost + rightCost + dims[i] * dims[k + 1] * dims[j + 1];
                        return cost < acc ? cost : acc;
                    });
                    return MapInsert(dpI, i * n + j, best);
                }));

            return MapGet(dp, n - 1) % Mod;
        };
    }
}
