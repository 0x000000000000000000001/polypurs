using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.AppOrderBook1000FFI;

public static class FFI
{
    private sealed class AvlNode<TVal>
    {
        public readonly int Key;
        public readonly TVal Val;
        public readonly int Height;
        public readonly AvlNode<TVal> Left;
        public readonly AvlNode<TVal> Right;

        public AvlNode(int key, TVal val, AvlNode<TVal> left, AvlNode<TVal> right)
        {
            Key = key;
            Val = val;
            Left = left;
            Right = right;
            int hl = left == null ? 0 : left.Height;
            int hr = right == null ? 0 : right.Height;
            Height = 1 + (hl > hr ? hl : hr);
        }
    }

    private readonly struct AvlMap<TVal>
    {
        private readonly AvlNode<TVal> _root;

        private AvlMap(AvlNode<TVal> root)
        {
            _root = root;
        }

        public static AvlMap<TVal> Empty => new AvlMap<TVal>(null);

        private static int Ht(AvlNode<TVal> n) => n == null ? 0 : n.Height;

        private static AvlNode<TVal> RotRight(AvlNode<TVal> y)
        {
            AvlNode<TVal> x = y.Left;
            return new AvlNode<TVal>(x.Key, x.Val, x.Left, new AvlNode<TVal>(y.Key, y.Val, x.Right, y.Right));
        }

        private static AvlNode<TVal> RotLeft(AvlNode<TVal> x)
        {
            AvlNode<TVal> y = x.Right;
            return new AvlNode<TVal>(y.Key, y.Val, new AvlNode<TVal>(x.Key, x.Val, x.Left, y.Left), y.Right);
        }

        private static AvlNode<TVal> Balance(int key, TVal val, AvlNode<TVal> left, AvlNode<TVal> right)
        {
            int bf = Ht(left) - Ht(right);
            if (bf > 1)
            {
                if (Ht(left.Left) < Ht(left.Right))
                {
                    return RotRight(new AvlNode<TVal>(key, val, RotLeft(left), right));
                }
                return RotRight(new AvlNode<TVal>(key, val, left, right));
            }
            if (bf < -1)
            {
                if (Ht(right.Right) < Ht(right.Left))
                {
                    return RotLeft(new AvlNode<TVal>(key, val, left, RotRight(right)));
                }
                return RotLeft(new AvlNode<TVal>(key, val, left, right));
            }
            return new AvlNode<TVal>(key, val, left, right);
        }

        private static AvlNode<TVal> InsertNode(AvlNode<TVal> node, int key, TVal val)
        {
            if (node == null) return new AvlNode<TVal>(key, val, null, null);
            if (key < node.Key) return Balance(node.Key, node.Val, InsertNode(node.Left, key, val), node.Right);
            if (key > node.Key) return Balance(node.Key, node.Val, node.Left, InsertNode(node.Right, key, val));
            return new AvlNode<TVal>(key, val, node.Left, node.Right);
        }

        private static (int Key, TVal Val, AvlNode<TVal> Remaining) PopMin(AvlNode<TVal> node)
        {
            if (node.Left == null) return (node.Key, node.Val, node.Right);
            var (k, v, nl) = PopMin(node.Left);
            return (k, v, Balance(node.Key, node.Val, nl, node.Right));
        }

        private static AvlNode<TVal> DeleteNode(AvlNode<TVal> node, int key)
        {
            if (node == null) return null;
            if (key < node.Key) return Balance(node.Key, node.Val, DeleteNode(node.Left, key), node.Right);
            if (key > node.Key) return Balance(node.Key, node.Val, node.Left, DeleteNode(node.Right, key));
            if (node.Left == null) return node.Right;
            if (node.Right == null) return node.Left;
            var (sk, sv, nr) = PopMin(node.Right);
            return Balance(sk, sv, node.Left, nr);
        }

        private static TAcc FoldNode<TAcc>(AvlNode<TVal> node, TAcc init, Func<TAcc, int, TVal, TAcc> f)
        {
            if (node == null) return init;
            TAcc b1 = FoldNode(node.Left, init, f);
            TAcc b2 = f(b1, node.Key, node.Val);
            return FoldNode(node.Right, b2, f);
        }

        public AvlMap<TVal> Insert(int key, TVal val) => new AvlMap<TVal>(InsertNode(_root, key, val));

        public AvlMap<TVal> Delete(int key) => new AvlMap<TVal>(DeleteNode(_root, key));

        public bool TryLookup(int key, out TVal val)
        {
            AvlNode<TVal> cur = _root;
            while (cur != null)
            {
                if (key < cur.Key) cur = cur.Left;
                else if (key > cur.Key) cur = cur.Right;
                else
                {
                    val = cur.Val;
                    return true;
                }
            }
            val = default;
            return false;
        }

        public bool TryFindMin(out int key, out TVal val)
        {
            AvlNode<TVal> cur = _root;
            if (cur == null)
            {
                key = 0;
                val = default;
                return false;
            }
            while (cur.Left != null) cur = cur.Left;
            key = cur.Key;
            val = cur.Val;
            return true;
        }

        public bool TryFindMax(out int key, out TVal val)
        {
            AvlNode<TVal> cur = _root;
            if (cur == null)
            {
                key = 0;
                val = default;
                return false;
            }
            while (cur.Right != null) cur = cur.Right;
            key = cur.Key;
            val = cur.Val;
            return true;
        }

        public TAcc FoldLeft<TAcc>(TAcc init, Func<TAcc, int, TVal, TAcc> f) =>
            FoldNode(_root, init, f);
    }

    private enum Side { Buy, Sell }

    private readonly record struct Order(int Id, Side Side, int Price, int Qty);

    private readonly record struct Book(AvlMap<Order[]> Bids, AvlMap<Order[]> Asks, int Volume, int Turnover);

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static AvlMap<Order[]> AddLevel(int price, Order ord, AvlMap<Order[]> m)
    {
        if (!m.TryLookup(price, out Order[] xs))
        {
            return m.Insert(price, new[] { ord });
        }
        var next = new Order[xs.Length + 1];
        Array.Copy(xs, next, xs.Length);
        next[xs.Length] = ord;
        return m.Insert(price, next);
    }

    private static (int Rem, Order[] Remaining, int Filled) MatchLevel(int qty0, Order[] queue)
    {
        var (rem, kept, filled) = queue.Aggregate(
            (Rem: qty0, Kept: new List<Order>(), Filled: 0),
            (st, o) =>
            {
                if (st.Rem <= 0)
                {
                    st.Kept.Add(o);
                    return (0, st.Kept, st.Filled);
                }
                if (o.Qty <= st.Rem)
                {
                    return (st.Rem - o.Qty, st.Kept, st.Filled + o.Qty);
                }
                st.Kept.Add(o with { Qty = o.Qty - st.Rem });
                return (0, st.Kept, st.Filled + st.Rem);
            });
        return (rem, kept.ToArray(), filled);
    }

    private static Book MatchBuy(Order ord, Book bk)
    {
        if (ord.Qty <= 0) return bk;
        if (bk.Asks.TryFindMin(out int askPrice, out Order[] queue) && askPrice <= ord.Price)
        {
            var (rem, rest, filled) = MatchLevel(ord.Qty, queue);
            AvlMap<Order[]> nextAsks = rest.Length == 0 ? bk.Asks.Delete(askPrice) : bk.Asks.Insert(askPrice, rest);
            Book bk1 = bk with
            {
                Asks = nextAsks,
                Volume = Mod(bk.Volume + filled, 1000003),
                Turnover = Mod(bk.Turnover + filled * askPrice, 1000003),
            };
            return MatchBuy(ord with { Qty = rem }, bk1);
        }
        return bk with { Bids = AddLevel(ord.Price, ord, bk.Bids) };
    }

    private static Book MatchSell(Order ord, Book bk)
    {
        if (ord.Qty <= 0) return bk;
        if (bk.Bids.TryFindMax(out int bidPrice, out Order[] queue) && bidPrice >= ord.Price)
        {
            var (rem, rest, filled) = MatchLevel(ord.Qty, queue);
            AvlMap<Order[]> nextBids = rest.Length == 0 ? bk.Bids.Delete(bidPrice) : bk.Bids.Insert(bidPrice, rest);
            Book bk1 = bk with
            {
                Bids = nextBids,
                Volume = Mod(bk.Volume + filled, 1000003),
                Turnover = Mod(bk.Turnover + filled * bidPrice, 1000003),
            };
            return MatchSell(ord with { Qty = rem }, bk1);
        }
        return bk with { Asks = AddLevel(ord.Price, ord, bk.Asks) };
    }

    private static Book ProcessOrder(Book bk, Order ord) =>
        ord.Side == Side.Buy ? MatchBuy(ord, bk) : MatchSell(ord, bk);

    private static Order[] BuildOrders(int n) =>
        Enumerable.Range(0, n).Select(i => new Order(
            i,
            i % 2 == 0 ? Side.Buy : Side.Sell,
            95 + Mod(i * 17 + 3, 20),
            1 + Mod(i * 7 + 2, 15))).ToArray();

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Order[] orders = BuildOrders(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < orders.Length ? count : orders.Length);
            Book init = new Book(AvlMap<Order[]>.Empty, AvlMap<Order[]>.Empty, 0, 0);
            Book finalBk = orders.Take(k).Aggregate(init, ProcessOrder);
            int bidCount = finalBk.Bids.FoldLeft(0, (acc, _, xs) => acc + xs.Length);
            int askCount = finalBk.Asks.FoldLeft(0, (acc, _, xs) => acc + xs.Length);
            return Mod(finalBk.Turnover + finalBk.Volume * 7 + bidCount * 13 + askCount * 19, 1000003);
        };
    }
}
