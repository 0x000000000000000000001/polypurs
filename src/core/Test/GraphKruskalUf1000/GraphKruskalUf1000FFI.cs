using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.GraphKruskalUf1000FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private readonly record struct Edge(int U, int V, int W);

    private enum Color { Red, Black }

    private abstract record RBMap;
    private sealed record Leaf : RBMap;
    private sealed record RBNode(Color Color, RBMap Left, int Key, int Val, RBMap Right) : RBMap;

    private static readonly RBMap EmptyMap = new Leaf();

    private static RBMap Balance(Color color, RBMap left, int key, int val, RBMap right) =>
        (color, left, key, val, right) switch
        {
            (Color.Black, RBNode(Color.Red, RBNode(Color.Red, var a, var xk, var xv, var b), var lk, var lv, var lr), var k, var v, var r) =>
                new RBNode(Color.Red, new RBNode(Color.Black, a, xk, xv, b), lk, lv, new RBNode(Color.Black, lr, k, v, r)),
            (Color.Black, RBNode(Color.Red, var ll, var lk, var lv, RBNode(Color.Red, var b, var yk, var yv, var c)), var k, var v, var r) =>
                new RBNode(Color.Red, new RBNode(Color.Black, ll, lk, lv, b), yk, yv, new RBNode(Color.Black, c, k, v, r)),
            (Color.Black, var l, var k, var v, RBNode(Color.Red, RBNode(Color.Red, var b, var yk, var yv, var c), var rk, var rv, var rr)) =>
                new RBNode(Color.Red, new RBNode(Color.Black, l, k, v, b), yk, yv, new RBNode(Color.Black, c, rk, rv, rr)),
            (Color.Black, var l, var k, var v, RBNode(Color.Red, var rl, var rk, var rv, RBNode(Color.Red, var c, var zk, var zv, var d))) =>
                new RBNode(Color.Red, new RBNode(Color.Black, l, k, v, rl), rk, rv, new RBNode(Color.Black, c, zk, zv, d)),
            _ => new RBNode(color, left, key, val, right)
        };

    private static RBMap Ins(RBMap t, int k, int v) =>
        t is RBNode n
            ? k < n.Key
                ? Balance(n.Color, Ins(n.Left, k, v), n.Key, n.Val, n.Right)
                : k > n.Key
                    ? Balance(n.Color, n.Left, n.Key, n.Val, Ins(n.Right, k, v))
                    : new RBNode(n.Color, n.Left, k, v, n.Right)
            : new RBNode(Color.Red, EmptyMap, k, v, EmptyMap);

    private static RBMap MapInsert(RBMap t, int k, int v) =>
        Ins(t, k, v) is RBNode n
            ? new RBNode(Color.Black, n.Left, n.Key, n.Val, n.Right)
            : EmptyMap;

    private static int MapGetOr(RBMap t, int k, int fallback)
    {
        while (t is RBNode n)
        {
            if (k < n.Key) t = n.Left;
            else if (k > n.Key) t = n.Right;
            else return n.Val;
        }
        return fallback;
    }

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static Edge[] MergeSort(ReadOnlySpan<Edge> edges)
    {
        if (edges.Length <= 1) return edges.ToArray();
        int mid = edges.Length / 2;
        Edge[] left = MergeSort(edges.Slice(0, mid));
        Edge[] right = MergeSort(edges.Slice(mid));
        Edge[] merged = new Edge[edges.Length];
        int i = 0, j = 0, k = 0;
        while (i < left.Length && j < right.Length)
        {
            merged[k++] = left[i].W <= right[j].W ? left[i++] : right[j++];
        }
        while (i < left.Length) merged[k++] = left[i++];
        while (j < right.Length) merged[k++] = right[j++];
        return merged;
    }

    private static (int Root, RBMap Parent) FindRoot(int x, RBMap parent)
    {
        int p = MapGetOr(parent, x, x);
        if (p == x) return (x, parent);
        var (root, p1) = FindRoot(p, parent);
        RBMap p2 = root == p ? p1 : MapInsert(p1, x, root);
        return (root, p2);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int fixtureN = size < 0 ? 0 : size;
        var edges = fixtureN == 0
            ? ImmutableArray<Edge>.Empty
            : Enumerable.Range(0, fixtureN)
                .SelectMany(u => new[]
                {
                    new Edge(u, Mod(u + 1, fixtureN), 1 + Mod(u * 17 + 3, 997)),
                    new Edge(u, Mod(u * 7 + 13, fixtureN), 1 + Mod(u * 31 + 11, 997)),
                    new Edge(u, Mod(u * 13 + 29, fixtureN), 1 + Mod(u * 47 + 5, 997))
                })
                .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > fixtureN ? fixtureN : count);
            if (n <= 1) return 0;
            int m = Math.Min(n * 3, edges.Length);
            Edge[] sorted = MergeSort(edges.AsSpan().Slice(0, m));
            var (_, _, taken, total) = sorted.Aggregate(
                (Parent: EmptyMap, Rank: EmptyMap, Taken: 0, Total: 0),
                (st, e) =>
                {
                    if (st.Taken >= n - 1 || e.U >= n || e.V >= n) return st;
                    var (ru, p1) = FindRoot(e.U, st.Parent);
                    var (rv, p2) = FindRoot(e.V, p1);
                    if (ru == rv) return (p2, st.Rank, st.Taken, st.Total);
                    int rku = MapGetOr(st.Rank, ru, 0);
                    int rkv = MapGetOr(st.Rank, rv, 0);
                    RBMap p3;
                    RBMap r3;
                    if (rku < rkv)
                    {
                        p3 = MapInsert(p2, ru, rv);
                        r3 = st.Rank;
                    }
                    else if (rku > rkv)
                    {
                        p3 = MapInsert(p2, rv, ru);
                        r3 = st.Rank;
                    }
                    else
                    {
                        p3 = MapInsert(p2, rv, ru);
                        r3 = MapInsert(st.Rank, ru, rku + 1);
                    }
                    return (p3, r3, st.Taken + 1, Mod(st.Total + e.W, ModVal));
                });
            return Mod(total * 13 + taken, ModVal);
        };
    }
}
