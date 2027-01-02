using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.TextCsvReport500FFI;

public static class FFI
{
    private readonly record struct RowStats(int Count, int TotalCents, int MaxCents);

    private sealed class AvlNode<TVal>
    {
        public readonly string Key;
        public readonly TVal Val;
        public readonly int Height;
        public readonly AvlNode<TVal> Left;
        public readonly AvlNode<TVal> Right;

        public AvlNode(string key, TVal val, AvlNode<TVal> left, AvlNode<TVal> right)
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

        private static AvlNode<TVal> Balance(string key, TVal val, AvlNode<TVal> left, AvlNode<TVal> right)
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

        private static AvlNode<TVal> InsertNode(AvlNode<TVal> node, string key, TVal val)
        {
            if (node == null) return new AvlNode<TVal>(key, val, null, null);
            int cmp = string.CompareOrdinal(key, node.Key);
            if (cmp < 0) return Balance(node.Key, node.Val, InsertNode(node.Left, key, val), node.Right);
            if (cmp > 0) return Balance(node.Key, node.Val, node.Left, InsertNode(node.Right, key, val));
            return new AvlNode<TVal>(key, val, node.Left, node.Right);
        }

        public AvlMap<TVal> Insert(string key, TVal val) =>
            new AvlMap<TVal>(InsertNode(_root, key, val));

        public bool TryLookup(string key, out TVal val)
        {
            AvlNode<TVal> cur = _root;
            while (cur != null)
            {
                int cmp = string.CompareOrdinal(key, cur.Key);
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

        private static TAcc FoldNode<TAcc>(AvlNode<TVal> node, TAcc init, Func<TAcc, string, TVal, TAcc> f)
        {
            if (node == null) return init;
            TAcc b1 = FoldNode(node.Left, init, f);
            TAcc b2 = f(b1, node.Key, node.Val);
            return FoldNode(node.Right, b2, f);
        }

        public TAcc FoldLeft<TAcc>(TAcc init, Func<TAcc, string, TVal, TAcc> f) =>
            FoldNode(_root, init, f);
    }

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static List<string> ParseCsvFields(string line)
    {
        List<string> Go(int i, int n, bool inQ, string cur, List<string> acc)
        {
            if (i >= n)
            {
                acc.Add(cur);
                return acc;
            }
            char c = line[i];
            if (c == '"')
            {
                if (inQ && i + 1 < n && line[i + 1] == '"')
                {
                    return Go(i + 2, n, true, cur + "\"", acc);
                }
                return Go(i + 1, n, !inQ, cur, acc);
            }
            if (c == ',' && !inQ)
            {
                acc.Add(cur);
                return Go(i + 1, n, false, "", acc);
            }
            return Go(i + 1, n, inQ, cur + c, acc);
        }
        return Go(0, line.Length, false, "", new List<string>());
    }

    private static int ParseIntSimple(string s)
    {
        int Go(int i, int n, int acc)
        {
            if (i >= n) return acc;
            char c = s[i];
            if (c >= '0' && c <= '9') return Go(i + 1, n, acc * 10 + (c - '0'));
            return acc;
        }
        return Go(0, s.Length, 0);
    }

    private static string MkCsv(int n)
    {
        string[] cats = { "books", "food", "tech", "home", "music", "games", "tools", "sport" };
        return string.Join("\n", Enumerable.Range(0, n).Select(i =>
        {
            string cat = cats[Mod(i, 8)];
            int qty = 1 + Mod(i * 3, 9);
            int price = 100 + Mod(i * 47 + 19, 900);
            string note = i % 5 == 0 ? "\"item, " + i + "\"" : "item_" + i;
            return i + "," + cat + "," + qty + "," + price + "," + note;
        }));
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        string csv = MkCsv(n);

        return countObj =>
        {
            int count = (int)countObj;
            int maxLines = count > 0 ? count : 0;
            AvlMap<RowStats> agg = csv.Split('\n').Take(maxLines).Aggregate(AvlMap<RowStats>.Empty, (m, line) =>
            {
                List<string> cols = ParseCsvFields(line);
                string cat = cols.Count > 1 ? cols[1] : "";
                if (cat.Length == 0) return m;
                int qty = ParseIntSimple(cols.Count > 2 ? cols[2] : "0");
                int price = ParseIntSimple(cols.Count > 3 ? cols[3] : "0");
                int amt = qty * price;
                if (m.TryLookup(cat, out RowStats st))
                {
                    return m.Insert(cat, new RowStats(
                        st.Count + 1,
                        st.TotalCents + amt,
                        st.MaxCents > amt ? st.MaxCents : amt));
                }
                return m.Insert(cat, new RowStats(1, amt, amt));
            });

            return agg.FoldLeft(0, (acc, _, st) =>
                Mod(acc * 31 + st.Count * 7 + st.TotalCents + st.MaxCents, 1000003));
        };
    }
}
