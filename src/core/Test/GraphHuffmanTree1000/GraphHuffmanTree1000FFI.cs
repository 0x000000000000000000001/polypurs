using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.GraphHuffmanTree1000FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private abstract record HTree(int Weight);
    private sealed record HLeaf(int Weight, int Sym) : HTree(Weight);
    private sealed record HNode(int Weight, HTree Left, HTree Right) : HTree(Weight);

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

    private static RBMap InsInc(RBMap t, int k) =>
        t is RBNode n
            ? k < n.Key
                ? Balance(n.Color, InsInc(n.Left, k), n.Key, n.Val, n.Right)
                : k > n.Key
                    ? Balance(n.Color, n.Left, n.Key, n.Val, InsInc(n.Right, k))
                    : new RBNode(n.Color, n.Left, k, n.Val + 1, n.Right)
            : new RBNode(Color.Red, EmptyMap, k, 1, EmptyMap);

    private static RBMap MapInc(RBMap t, int k) =>
        InsInc(t, k) is RBNode n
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
        return 0;
    }

    // Persistent leftist min-heap ordered by Huffman tree weight.
    private abstract record Heap;
    private sealed record EmptyHeapRec : Heap;
    private sealed record HeapNode(int Rank, HTree Tree, Heap Left, Heap Right) : Heap;

    private static readonly Heap EmptyHeap = new EmptyHeapRec();

    private static int HeapRank(Heap h) => h is HeapNode n ? n.Rank : 0;

    private static Heap MkHeap(HTree tree, Heap a, Heap b)
    {
        int ra = HeapRank(a);
        int rb = HeapRank(b);
        return ra >= rb
            ? new HeapNode(rb + 1, tree, a, b)
            : new HeapNode(ra + 1, tree, b, a);
    }

    private static Heap HeapMerge(Heap h1, Heap h2)
    {
        if (h1 is not HeapNode n1) return h2;
        if (h2 is not HeapNode n2) return h1;
        return n1.Tree.Weight <= n2.Tree.Weight
            ? MkHeap(n1.Tree, n1.Left, HeapMerge(n1.Right, h2))
            : MkHeap(n2.Tree, n2.Left, HeapMerge(h1, n2.Right));
    }

    private static Heap HeapPush(Heap h, HTree t) =>
        HeapMerge(new HeapNode(1, t, EmptyHeap, EmptyHeap), h);

    private static HTree BuildTree(Heap heap)
    {
        if (heap is not HeapNode topA) return new HLeaf(0, 0);
        Heap h1 = HeapMerge(topA.Left, topA.Right);
        if (h1 is not HeapNode topB) return topA.Tree;
        Heap h2 = HeapMerge(topB.Left, topB.Right);
        HTree combined = new HNode(topA.Tree.Weight + topB.Tree.Weight, topA.Tree, topB.Tree);
        return BuildTree(HeapPush(h2, combined));
    }

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static int WeightedDepthSum(int depth, HTree t) =>
        t switch
        {
            HLeaf leaf => Mod(leaf.Weight * depth + leaf.Sym, ModVal),
            HNode node => Mod(WeightedDepthSum(depth + 1, node.Left) + WeightedDepthSum(depth + 1, node.Right), ModVal),
            _ => 0
        };

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        var syms = Enumerable.Range(0, n0)
            .Select(i => Mod(i * 37 + 11, 256))
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > syms.Length ? syms.Length : count);
            RBMap freqs = syms.Take(k).Aggregate(EmptyMap, MapInc);
            Heap initHeap = Enumerable.Range(0, 256).Aggregate(EmptyHeap, (hp, sym) =>
            {
                int w = MapGet(freqs, sym);
                return w > 0 ? HeapPush(hp, new HLeaf(w, sym)) : hp;
            });
            HTree tree = BuildTree(initHeap);
            int bits = WeightedDepthSum(0, tree);
            return Enumerable.Range(0, 256)
                .Aggregate(bits, (acc, sym) => Mod(acc * 3 + MapGet(freqs, sym), ModVal));
        };
    }
}
