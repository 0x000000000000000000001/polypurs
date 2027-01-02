using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.GraphGridDijkstra24FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;
    private const int Inf = 1_000_000_000;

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

    private static int MapGet(RBMap t, int k)
    {
        while (t is RBNode n)
        {
            if (k < n.Key) t = n.Left;
            else if (k > n.Key) t = n.Right;
            else return n.Val;
        }
        return Inf;
    }

    // Persistent leftist min-heap keyed by distance.
    private abstract record Heap;
    private sealed record EmptyHeapRec : Heap;
    private sealed record HeapNode(int Rank, int Dist, int Node, Heap Left, Heap Right) : Heap;

    private static readonly Heap EmptyHeap = new EmptyHeapRec();

    private static int HeapRank(Heap h) => h is HeapNode n ? n.Rank : 0;

    private static Heap MkHeap(int d, int u, Heap a, Heap b)
    {
        int ra = HeapRank(a);
        int rb = HeapRank(b);
        return ra >= rb
            ? new HeapNode(rb + 1, d, u, a, b)
            : new HeapNode(ra + 1, d, u, b, a);
    }

    private static Heap HeapMerge(Heap h1, Heap h2)
    {
        if (h1 is not HeapNode n1) return h2;
        if (h2 is not HeapNode n2) return h1;
        return n1.Dist <= n2.Dist
            ? MkHeap(n1.Dist, n1.Node, n1.Left, HeapMerge(n1.Right, h2))
            : MkHeap(n2.Dist, n2.Node, n2.Left, HeapMerge(h1, n2.Right));
    }

    private static Heap HeapPush(Heap h, int d, int u) =>
        HeapMerge(new HeapNode(1, d, u, EmptyHeap, EmptyHeap), h);

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static (RBMap Dist, Heap Queue) Relax(
        (RBMap Dist, Heap Queue) st,
        int d,
        int v,
        ImmutableArray<int> weights)
    {
        int nd = d + weights[v];
        return nd < MapGet(st.Dist, v)
            ? (MapInsert(st.Dist, v, nd), HeapPush(st.Queue, nd, v))
            : st;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int fixtureSize = size < 0 ? 0 : size;
        var weights = Enumerable.Range(0, fixtureSize * fixtureSize)
            .Select(i => 1 + Mod(i * 29 + 13, 19))
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int sz = count < 0 ? 0 : (count > fixtureSize ? fixtureSize : count);
            if (sz == 0) return 0;
            int total = sz * sz;
            int w0 = weights[0];
            RBMap dist = MapInsert(EmptyMap, 0, w0);
            Heap heap = HeapPush(EmptyHeap, w0, 0);

            while (heap is HeapNode top)
            {
                int d = top.Dist;
                int u = top.Node;
                heap = HeapMerge(top.Left, top.Right);
                if (d > MapGet(dist, u)) continue;

                int r = u / sz;
                int c = u % sz;
                var st = (dist, heap);
                if (r > 0) st = Relax(st, d, u - sz, weights);
                if (r + 1 < sz) st = Relax(st, d, u + sz, weights);
                if (c > 0) st = Relax(st, d, u - 1, weights);
                if (c + 1 < sz) st = Relax(st, d, u + 1, weights);
                (dist, heap) = st;
            }

            return Enumerable.Range(0, total)
                .Aggregate(0, (acc, i) => Mod(acc * 7 + MapGet(dist, i), ModVal));
        };
    }
}
