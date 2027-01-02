using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.CacheLfu2000FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private readonly record struct RankKey(int Freq, int Tick) : IComparable<RankKey>
    {
        public int CompareTo(RankKey other)
        {
            int c = Freq.CompareTo(other.Freq);
            return c != 0 ? c : Tick.CompareTo(other.Tick);
        }
    }

    private readonly record struct Entry(int Val, int Freq, int Tick);

    private sealed record AvlNode<TKey, TVal>(
        TKey Key,
        TVal Val,
        int Height,
        int Size,
        AvlNode<TKey, TVal> Left,
        AvlNode<TKey, TVal> Right)
        where TKey : IComparable<TKey>;

    private readonly record struct AvlMap<TKey, TVal>(AvlNode<TKey, TVal> Root)
        where TKey : IComparable<TKey>
    {
        public static readonly AvlMap<TKey, TVal> Empty = new AvlMap<TKey, TVal>(null);

        public int Count => NodeSize(Root);

        private static int NodeHeight(AvlNode<TKey, TVal> n) => n == null ? 0 : n.Height;
        private static int NodeSize(AvlNode<TKey, TVal> n) => n == null ? 0 : n.Size;

        private static AvlNode<TKey, TVal> Mk(TKey key, TVal val, AvlNode<TKey, TVal> left, AvlNode<TKey, TVal> right) =>
            new AvlNode<TKey, TVal>(
                key,
                val,
                1 + Math.Max(NodeHeight(left), NodeHeight(right)),
                1 + NodeSize(left) + NodeSize(right),
                left,
                right);

        private static AvlNode<TKey, TVal> RotRight(AvlNode<TKey, TVal> y)
        {
            var x = y.Left;
            var newY = Mk(y.Key, y.Val, x.Right, y.Right);
            return Mk(x.Key, x.Val, x.Left, newY);
        }

        private static AvlNode<TKey, TVal> RotLeft(AvlNode<TKey, TVal> x)
        {
            var y = x.Right;
            var newX = Mk(x.Key, x.Val, x.Left, y.Left);
            return Mk(y.Key, y.Val, newX, y.Right);
        }

        private static AvlNode<TKey, TVal> Balance(TKey key, TVal val, AvlNode<TKey, TVal> left, AvlNode<TKey, TVal> right)
        {
            int bf = NodeHeight(left) - NodeHeight(right);
            if (bf > 1)
            {
                if (NodeHeight(left.Left) < NodeHeight(left.Right))
                {
                    var nl = RotLeft(left);
                    return RotRight(Mk(key, val, nl, right));
                }
                return RotRight(Mk(key, val, left, right));
            }
            if (bf < -1)
            {
                if (NodeHeight(right.Right) < NodeHeight(right.Left))
                {
                    var nr = RotRight(right);
                    return RotLeft(Mk(key, val, left, nr));
                }
                return RotLeft(Mk(key, val, left, right));
            }
            return Mk(key, val, left, right);
        }

        private static AvlNode<TKey, TVal> InsertNode(AvlNode<TKey, TVal> node, TKey key, TVal val)
        {
            if (node == null) return Mk(key, val, null, null);
            int cmp = key.CompareTo(node.Key);
            if (cmp < 0) return Balance(node.Key, node.Val, InsertNode(node.Left, key, val), node.Right);
            if (cmp > 0) return Balance(node.Key, node.Val, node.Left, InsertNode(node.Right, key, val));
            return Mk(key, val, node.Left, node.Right);
        }

        private static (TKey Key, TVal Val, AvlNode<TKey, TVal> Next) PopMin(AvlNode<TKey, TVal> node)
        {
            if (node.Left == null) return (node.Key, node.Val, node.Right);
            var (k, v, nl) = PopMin(node.Left);
            return (k, v, Balance(node.Key, node.Val, nl, node.Right));
        }

        private static AvlNode<TKey, TVal> DeleteNode(AvlNode<TKey, TVal> node, TKey key)
        {
            if (node == null) return null;
            int cmp = key.CompareTo(node.Key);
            if (cmp < 0) return Balance(node.Key, node.Val, DeleteNode(node.Left, key), node.Right);
            if (cmp > 0) return Balance(node.Key, node.Val, node.Left, DeleteNode(node.Right, key));
            if (node.Left == null) return node.Right;
            if (node.Right == null) return node.Left;
            var (sk, sv, nr) = PopMin(node.Right);
            return Balance(sk, sv, node.Left, nr);
        }

        public bool TryLookup(TKey key, out TVal val)
        {
            var cur = Root;
            while (cur != null)
            {
                int cmp = key.CompareTo(cur.Key);
                if (cmp < 0) cur = cur.Left;
                else if (cmp > 0) cur = cur.Right;
                else
                {
                    val = cur.Val;
                    return true;
                }
            }
            val = default;
            return false;
        }

        public bool TryFindMin(out TKey key, out TVal val)
        {
            var cur = Root;
            if (cur == null)
            {
                key = default;
                val = default;
                return false;
            }
            while (cur.Left != null) cur = cur.Left;
            key = cur.Key;
            val = cur.Val;
            return true;
        }

        public AvlMap<TKey, TVal> Insert(TKey key, TVal val) => new AvlMap<TKey, TVal>(InsertNode(Root, key, val));
        public AvlMap<TKey, TVal> Delete(TKey key) => new AvlMap<TKey, TVal>(DeleteNode(Root, key));
    }

    private abstract record Op;
    private sealed record GetOp(int Key) : Op;
    private sealed record PutOp(int Key, int Val) : Op;

    private sealed record LfuState(
        int Cap,
        int Tick,
        AvlMap<int, Entry> ByKey,
        AvlMap<RankKey, int> ByRank,
        int Acc);

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static LfuState LfuGet(int k, LfuState st)
    {
        if (!st.ByKey.TryLookup(k, out Entry e))
        {
            return st with { Acc = Mod(st.Acc * 5 + 1, ModVal) };
        }
        int t = st.Tick + 1;
        int f = e.Freq + 1;
        var byRank = st.ByRank.Delete(new RankKey(e.Freq, e.Tick)).Insert(new RankKey(f, t), k);
        var byKey = st.ByKey.Insert(k, new Entry(e.Val, f, t));
        return new LfuState(st.Cap, t, byKey, byRank, Mod(st.Acc * 5 + e.Val, ModVal));
    }

    private static LfuState LfuPut(int k, int val, LfuState st)
    {
        int t = st.Tick + 1;
        if (st.ByKey.TryLookup(k, out Entry e))
        {
            int f = e.Freq + 1;
            var byRank = st.ByRank.Delete(new RankKey(e.Freq, e.Tick)).Insert(new RankKey(f, t), k);
            var byKey = st.ByKey.Insert(k, new Entry(val, f, t));
            return new LfuState(st.Cap, t, byKey, byRank, st.Acc);
        }
        var byKey1 = st.ByKey;
        var byRank1 = st.ByRank;
        if (byKey1.Count >= st.Cap && byRank1.TryFindMin(out RankKey minRank, out int victim))
        {
            byKey1 = byKey1.Delete(victim);
            byRank1 = byRank1.Delete(minRank);
        }
        return new LfuState(
            st.Cap,
            t,
            byKey1.Insert(k, new Entry(val, 1, t)),
            byRank1.Insert(new RankKey(1, t), k),
            st.Acc);
    }

    private static LfuState StepOp(LfuState st, Op op) =>
        op switch
        {
            GetOp g => LfuGet(g.Key, st),
            PutOp p => LfuPut(p.Key, p.Val, st),
            _ => st
        };

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        var ops = Enumerable.Range(0, n0)
            .Select<int, Op>(i =>
            {
                int k = Mod(i * 29 + 7, 180);
                return i % 3 == 0 ? new PutOp(k, Mod(i * 13 + 3, 997)) : new GetOp(k);
            })
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > ops.Length ? ops.Length : count);
            var init = new LfuState(128, 0, AvlMap<int, Entry>.Empty, AvlMap<RankKey, int>.Empty, 0);
            return ops.Take(k).Aggregate(init, StepOp).Acc;
        };
    }
}
