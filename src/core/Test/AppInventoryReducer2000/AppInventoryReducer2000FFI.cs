using System;
using System.Linq;

namespace Test.AppInventoryReducer2000FFI;

public static class FFI
{
    private sealed class AvlNode<TVal>
    {
        public readonly int Key;
        public readonly TVal Val;
        public readonly int Height;
        public readonly int Size;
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
            Size = 1 + (left == null ? 0 : left.Size) + (right == null ? 0 : right.Size);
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

        public int Count => _root == null ? 0 : _root.Size;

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

        private static AvlNode<TVal> MapNode(AvlNode<TVal> node, Func<TVal, TVal> f)
        {
            if (node == null) return null;
            return new AvlNode<TVal>(node.Key, f(node.Val), MapNode(node.Left, f), MapNode(node.Right, f));
        }

        private static TAcc FoldNode<TAcc>(AvlNode<TVal> node, TAcc init, Func<TAcc, int, TVal, TAcc> f)
        {
            if (node == null) return init;
            TAcc b1 = FoldNode(node.Left, init, f);
            TAcc b2 = f(b1, node.Key, node.Val);
            return FoldNode(node.Right, b2, f);
        }

        public AvlMap<TVal> Insert(int key, TVal val) =>
            new AvlMap<TVal>(InsertNode(_root, key, val));

        public AvlMap<TVal> MapValues(Func<TVal, TVal> f) =>
            new AvlMap<TVal>(MapNode(_root, f));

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

        public TAcc FoldLeft<TAcc>(TAcc init, Func<TAcc, int, TVal, TAcc> f) =>
            FoldNode(_root, init, f);
    }

    private sealed record ItemRec(int Sku, string Name, int Qty, int Reserved, int PriceCents, int Bin, int Category);

    private abstract record Action;
    private sealed record AddItem(int Sku, string Name, int PriceCents, int Category, int Bin) : Action;
    private sealed record Restock(int Sku, int Delta) : Action;
    private sealed record Sell(int Sku, int Delta) : Action;
    private sealed record Reserve(int Sku, int Delta) : Action;
    private sealed record Release(int Sku, int Delta) : Action;
    private sealed record Reprice(int Sku, int NewPrice) : Action;
    private sealed record MoveBin(int Sku, int NewBin) : Action;
    private sealed record Rename(int Sku, string NewName) : Action;
    private sealed record DiscountCat(int Category, int Pct) : Action;
    private sealed record Audit(int Tag) : Action;

    private readonly record struct InvState(AvlMap<ItemRec> Items, int Revenue, int Audits);

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static InvState Reduce(InvState st, Action act) => act switch
    {
        AddItem r => st with
        {
            Items = st.Items.Insert(r.Sku, new ItemRec(r.Sku, r.Name, 10, 0, r.PriceCents, r.Bin, r.Category)),
        },
        Restock r => st.Items.TryLookup(r.Sku, out ItemRec it)
            ? st with { Items = st.Items.Insert(r.Sku, it with { Qty = it.Qty + r.Delta }) }
            : st,
        Sell r => st.Items.TryLookup(r.Sku, out ItemRec it)
            ? ReduceSell(st, r.Sku, it, r.Delta)
            : st,
        Reserve r => st.Items.TryLookup(r.Sku, out ItemRec it)
            ? st with
            {
                Items = st.Items.Insert(
                    r.Sku,
                    it with { Reserved = it.Reserved + Math.Min(it.Qty - it.Reserved, r.Delta) }),
            }
            : st,
        Release r => st.Items.TryLookup(r.Sku, out ItemRec it)
            ? st with
            {
                Items = st.Items.Insert(
                    r.Sku,
                    it with { Reserved = it.Reserved - Math.Min(it.Reserved, r.Delta) }),
            }
            : st,
        Reprice r => st.Items.TryLookup(r.Sku, out ItemRec it)
            ? st with { Items = st.Items.Insert(r.Sku, it with { PriceCents = r.NewPrice }) }
            : st,
        MoveBin r => st.Items.TryLookup(r.Sku, out ItemRec it)
            ? st with { Items = st.Items.Insert(r.Sku, it with { Bin = r.NewBin }) }
            : st,
        Rename r => st.Items.TryLookup(r.Sku, out ItemRec it)
            ? st with { Items = st.Items.Insert(r.Sku, it with { Name = r.NewName }) }
            : st,
        DiscountCat r => st with
        {
            Items = st.Items.MapValues(it => it.Category == r.Category
                ? it with { PriceCents = Math.Max(10, (it.PriceCents * (100 - r.Pct)) / 100) }
                : it),
        },
        Audit r => st with { Audits = Mod(st.Audits + r.Tag + st.Items.Count, 1000003) },
        _ => st,
    };

    private static InvState ReduceSell(InvState st, int sku, ItemRec it, int delta)
    {
        int avail = it.Qty - it.Reserved;
        int sold = avail < delta ? avail : delta;
        if (sold <= 0) return st;
        return st with
        {
            Items = st.Items.Insert(sku, it with { Qty = it.Qty - sold }),
            Revenue = Mod(st.Revenue + sold * it.PriceCents, 1000003),
        };
    }

    private static Action[] BuildActions(int n) =>
        Enumerable.Range(0, n).Select<int, Action>(i =>
        {
            if (i < 64)
            {
                return new AddItem(i, "sku_" + i, 100 + Mod(i * 37, 900), Mod(i, 6), Mod(i, 16));
            }
            int sku = Mod(i * 23 + 7, 64);
            return Mod(i, 10) switch
            {
                0 => new Restock(sku, 1 + Mod(i, 12)),
                1 => new Sell(sku, 1 + Mod(i, 7)),
                2 => new Reserve(sku, 1 + Mod(i, 5)),
                3 => new Release(sku, 1 + Mod(i, 4)),
                4 => new Reprice(sku, 120 + Mod(i * 19, 800)),
                5 => new MoveBin(sku, Mod(i * 5, 16)),
                6 => new Rename(sku, "rn_" + Mod(i, 31)),
                7 => new Sell(sku, 2),
                8 => Mod(i, 40) == 8 ? new DiscountCat(Mod(i, 6), 5) : new Restock(sku, 3),
                _ => new Audit(Mod(i, 97)),
            };
        }).ToArray();

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Action[] actions = BuildActions(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < actions.Length ? count : actions.Length);
            InvState init = new InvState(AvlMap<ItemRec>.Empty, 0, 0);
            InvState finalSt = actions.Take(k).Aggregate(init, Reduce);
            int stockHash = finalSt.Items.FoldLeft(0, (acc, _, it) =>
                Mod(acc * 7 + it.Qty * 3 + it.Reserved + it.PriceCents + it.Bin, 1000003));
            return Mod(finalSt.Revenue + finalSt.Audits * 13 + stockHash, 1000003);
        };
    }
}
