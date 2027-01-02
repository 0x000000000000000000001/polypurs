using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.AppSalesJoin1000FFI;

public static class FFI
{
    private sealed class AvlNode<TKey, TVal>
    {
        public readonly TKey Key;
        public readonly TVal Val;
        public readonly int Height;
        public readonly AvlNode<TKey, TVal> Left;
        public readonly AvlNode<TKey, TVal> Right;

        public AvlNode(TKey key, TVal val, AvlNode<TKey, TVal> left, AvlNode<TKey, TVal> right)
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

    private readonly struct AvlMap<TKey, TVal> where TKey : IComparable<TKey>
    {
        private readonly AvlNode<TKey, TVal> _root;

        private AvlMap(AvlNode<TKey, TVal> root)
        {
            _root = root;
        }

        public static AvlMap<TKey, TVal> Empty => new AvlMap<TKey, TVal>(null);

        private static int Ht(AvlNode<TKey, TVal> n) => n == null ? 0 : n.Height;

        private static AvlNode<TKey, TVal> RotRight(AvlNode<TKey, TVal> y)
        {
            AvlNode<TKey, TVal> x = y.Left;
            return new AvlNode<TKey, TVal>(x.Key, x.Val, x.Left, new AvlNode<TKey, TVal>(y.Key, y.Val, x.Right, y.Right));
        }

        private static AvlNode<TKey, TVal> RotLeft(AvlNode<TKey, TVal> x)
        {
            AvlNode<TKey, TVal> y = x.Right;
            return new AvlNode<TKey, TVal>(y.Key, y.Val, new AvlNode<TKey, TVal>(x.Key, x.Val, x.Left, y.Left), y.Right);
        }

        private static AvlNode<TKey, TVal> Balance(TKey key, TVal val, AvlNode<TKey, TVal> left, AvlNode<TKey, TVal> right)
        {
            int bf = Ht(left) - Ht(right);
            if (bf > 1)
            {
                if (Ht(left.Left) < Ht(left.Right))
                {
                    return RotRight(new AvlNode<TKey, TVal>(key, val, RotLeft(left), right));
                }
                return RotRight(new AvlNode<TKey, TVal>(key, val, left, right));
            }
            if (bf < -1)
            {
                if (Ht(right.Right) < Ht(right.Left))
                {
                    return RotLeft(new AvlNode<TKey, TVal>(key, val, left, RotRight(right)));
                }
                return RotLeft(new AvlNode<TKey, TVal>(key, val, left, right));
            }
            return new AvlNode<TKey, TVal>(key, val, left, right);
        }

        private static AvlNode<TKey, TVal> InsertNode(AvlNode<TKey, TVal> node, TKey key, TVal val)
        {
            if (node == null) return new AvlNode<TKey, TVal>(key, val, null, null);
            int cmp = key.CompareTo(node.Key);
            if (cmp < 0) return Balance(node.Key, node.Val, InsertNode(node.Left, key, val), node.Right);
            if (cmp > 0) return Balance(node.Key, node.Val, node.Left, InsertNode(node.Right, key, val));
            return new AvlNode<TKey, TVal>(key, val, node.Left, node.Right);
        }

        private static void CollectValues(AvlNode<TKey, TVal> node, List<TVal> acc)
        {
            if (node == null) return;
            CollectValues(node.Left, acc);
            acc.Add(node.Val);
            CollectValues(node.Right, acc);
        }

        public AvlMap<TKey, TVal> Insert(TKey key, TVal val) =>
            new AvlMap<TKey, TVal>(InsertNode(_root, key, val));

        public bool TryLookup(TKey key, out TVal val)
        {
            AvlNode<TKey, TVal> cur = _root;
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

        public List<TVal> Values()
        {
            var acc = new List<TVal>();
            CollectValues(_root, acc);
            return acc;
        }
    }

    private readonly record struct GroupKey(int Region, int Cat) : IComparable<GroupKey>
    {
        public int CompareTo(GroupKey other)
        {
            int c = Region.CompareTo(other.Region);
            return c != 0 ? c : Cat.CompareTo(other.Cat);
        }
    }

    private readonly record struct Product(int ProdId, int Cat, int UnitPrice, int Cost);
    private readonly record struct Sale(int ProdId, int Region, int Qty);
    private readonly record struct GroupAgg(int Revenue, int Profit, int Units);

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static Product[] BuildProducts(int n) =>
        Enumerable.Range(0, n).Select(i =>
        {
            int cost = 20 + Mod(i * 19 + 5, 180);
            return new Product(i, Mod(i, 10), cost + 10 + Mod(i * 13, 90), cost);
        }).ToArray();

    private static Sale[] BuildSales(int n) =>
        Enumerable.Range(0, n).Select(i => new Sale(
            Mod(i * 37 + 11, 120),
            Mod(i * 7 + 3, 8),
            1 + Mod(i * 5, 12))).ToArray();

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Product[] prods = BuildProducts(100);
        Sale[] sales = BuildSales(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < sales.Length ? count : sales.Length);

            AvlMap<int, Product> prodMap = prods.Aggregate(
                AvlMap<int, Product>.Empty,
                (m, p) => m.Insert(p.ProdId, p));

            AvlMap<GroupKey, GroupAgg> grouped = sales.Take(k).Aggregate(
                AvlMap<GroupKey, GroupAgg>.Empty,
                (m, s) =>
                {
                    if (!prodMap.TryLookup(s.ProdId, out Product p)) return m;
                    var key = new GroupKey(s.Region, p.Cat);
                    int rev = s.Qty * p.UnitPrice;
                    int prof = s.Qty * (p.UnitPrice - p.Cost);
                    if (m.TryLookup(key, out GroupAgg g))
                    {
                        return m.Insert(key, new GroupAgg(g.Revenue + rev, g.Profit + prof, g.Units + s.Qty));
                    }
                    return m.Insert(key, new GroupAgg(rev, prof, s.Qty));
                });

            return grouped.Values()
                .OrderByDescending(g => g.Profit)
                .Aggregate(0, (acc, g) => Mod(acc * 31 + g.Revenue + g.Profit * 3 + g.Units, 1000003));
        };
    }
}
