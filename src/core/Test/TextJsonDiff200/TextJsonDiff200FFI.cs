using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.TextJsonDiff200FFI;

public static class FFI
{
    private sealed class AvlNode<TVal>
    {
        public readonly string Key;
        public readonly TVal Val;
        public readonly int Height;
        public readonly int Size;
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
            var newY = new AvlNode<TVal>(y.Key, y.Val, x.Right, y.Right);
            return new AvlNode<TVal>(x.Key, x.Val, x.Left, newY);
        }

        private static AvlNode<TVal> RotLeft(AvlNode<TVal> x)
        {
            AvlNode<TVal> y = x.Right;
            var newX = new AvlNode<TVal>(x.Key, x.Val, x.Left, y.Left);
            return new AvlNode<TVal>(y.Key, y.Val, newX, y.Right);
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

        private static void Collect(AvlNode<TVal> node, List<(string Key, TVal Val)> acc)
        {
            if (node == null) return;
            Collect(node.Left, acc);
            acc.Add((node.Key, node.Val));
            Collect(node.Right, acc);
        }

        public List<(string Key, TVal Val)> Entries()
        {
            var acc = new List<(string, TVal)>(Count);
            Collect(_root, acc);
            return acc;
        }
    }

    private abstract record JVal;
    private sealed record JNull : JVal;
    private sealed record JBool(bool Value) : JVal;
    private sealed record JInt(int Value) : JVal;
    private sealed record JStr(string Value) : JVal;
    private sealed record JArr(JVal[] Items) : JVal;
    private sealed record JObj(AvlMap<JVal> Fields) : JVal;

    private abstract record Patch;
    private sealed record Added(string Key, JVal Val) : Patch;
    private sealed record Removed(string Key) : Patch;
    private sealed record Changed(string Key, JVal Val) : Patch;
    private sealed record Nested(string Key, Patch[] Sub) : Patch;

    private static readonly JVal NullVal = new JNull();

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static bool JValEq(JVal a, JVal b)
    {
        if (ReferenceEquals(a, b)) return true;
        return (a, b) switch
        {
            (JNull, JNull) => true,
            (JBool x, JBool y) => x.Value == y.Value,
            (JInt x, JInt y) => x.Value == y.Value,
            (JStr x, JStr y) => string.Equals(x.Value, y.Value, StringComparison.Ordinal),
            (JArr x, JArr y) => x.Items.Length == y.Items.Length &&
                x.Items.Zip(y.Items, JValEq).All(eq => eq),
            (JObj x, JObj y) => x.Fields.Count == y.Fields.Count &&
                x.Fields.Entries().Zip(y.Fields.Entries(), (ea, eb) =>
                    string.Equals(ea.Key, eb.Key, StringComparison.Ordinal) && JValEq(ea.Val, eb.Val)).All(eq => eq),
            _ => false,
        };
    }

    private static Patch[] DiffObj(AvlMap<JVal> a, AvlMap<JVal> b)
    {
        var onA = a.Entries().Aggregate(new List<Patch>(), (acc, entry) =>
        {
            if (!b.TryLookup(entry.Key, out JVal vb))
            {
                acc.Add(new Removed(entry.Key));
            }
            else if (!JValEq(entry.Val, vb))
            {
                if (entry.Val is JObj ma && vb is JObj mb)
                {
                    Patch[] sub = DiffObj(ma.Fields, mb.Fields);
                    if (sub.Length > 0) acc.Add(new Nested(entry.Key, sub));
                }
                else
                {
                    acc.Add(new Changed(entry.Key, vb));
                }
            }
            return acc;
        });

        var onB = b.Entries().Aggregate(onA, (acc, entry) =>
        {
            if (!a.TryLookup(entry.Key, out _))
            {
                acc.Add(new Added(entry.Key, entry.Val));
            }
            return acc;
        });

        return onB.ToArray();
    }

    private static int ScorePatch(Patch p) => p switch
    {
        Added => 3,
        Removed => 5,
        Changed c => c.Val switch
        {
            JInt n => 7 + Mod(n.Value, 19),
            JBool b => b.Value ? 11 : 13,
            _ => 17,
        },
        Nested ns => ns.Sub.Aggregate(1, (acc, sub) => Mod(acc * 3 + ScorePatch(sub), 1000003)),
        _ => 0,
    };

    private static AvlMap<JVal> MkNode(int variant, int i)
    {
        AvlMap<JVal> meta = AvlMap<JVal>.Empty
            .Insert("ver", new JInt(1 + (variant == 1 && i % 4 == 0 ? 1 : 0)))
            .Insert("tag", new JStr(variant == 1 && i % 6 == 0 ? "new" : "old"));

        AvlMap<JVal> baseMap = AvlMap<JVal>.Empty
            .Insert("id", new JInt(i))
            .Insert("score", new JInt(Mod(i * 13 + variant * (i % 5 == 0 ? 7 : 0), 500)))
            .Insert("flag", new JBool(Mod(i + variant * (i % 9 == 0 ? 1 : 0), 2) == 0))
            .Insert("meta", new JObj(meta));

        if (variant == 0 && i % 11 == 0) return baseMap.Insert("legacy", NullVal);
        if (variant == 1 && i % 13 == 0) return baseMap.Insert("extra", new JInt(i + 1));
        return baseMap;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        AvlMap<JVal>[] lefts = Enumerable.Range(0, n).Select(i => MkNode(0, i)).ToArray();
        AvlMap<JVal>[] rights = Enumerable.Range(0, n).Select(i => MkNode(1, i)).ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < lefts.Length ? count : lefts.Length);
            return lefts.Take(k).Zip(rights.Take(k), (a, b) => (a, b)).Aggregate(0, (acc, pair) =>
            {
                Patch[] ps = DiffObj(pair.a, pair.b);
                return ps.Aggregate(acc, (s, p) => Mod(s * 7 + ScorePatch(p), 1000003));
            });
        };
    }
}
