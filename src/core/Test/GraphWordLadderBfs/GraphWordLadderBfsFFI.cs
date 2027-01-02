using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Test.GraphWordLadderBfsFFI;

public static class FFI
{
    private const int ModVal = 1_000_003;
    private static readonly char[] Alphabet = { 'a', 'b', 'c', 'd' };

    private enum Color { Red, Black }

    private abstract record RBMap;
    private sealed record Leaf : RBMap;
    private sealed record RBNode(Color Color, RBMap Left, string Key, int Val, RBMap Right) : RBMap;

    private static readonly RBMap EmptyMap = new Leaf();

    private static RBMap Balance(Color color, RBMap left, string key, int val, RBMap right) =>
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

    private static RBMap Ins(RBMap t, string k, int v)
    {
        if (t is not RBNode n) return new RBNode(Color.Red, EmptyMap, k, v, EmptyMap);
        int cmp = string.CompareOrdinal(k, n.Key);
        if (cmp < 0) return Balance(n.Color, Ins(n.Left, k, v), n.Key, n.Val, n.Right);
        if (cmp > 0) return Balance(n.Color, n.Left, n.Key, n.Val, Ins(n.Right, k, v));
        return new RBNode(n.Color, n.Left, k, v, n.Right);
    }

    private static RBMap MapInsert(RBMap t, string k, int v) =>
        Ins(t, k, v) is RBNode n
            ? new RBNode(Color.Black, n.Left, n.Key, n.Val, n.Right)
            : EmptyMap;

    private static bool MapMember(RBMap t, string k)
    {
        while (t is RBNode n)
        {
            int cmp = string.CompareOrdinal(k, n.Key);
            if (cmp < 0) t = n.Left;
            else if (cmp > 0) t = n.Right;
            else return true;
        }
        return false;
    }

    private static int MapFoldl(RBMap t, int acc, Func<int, int, int> f)
    {
        if (t is not RBNode n) return acc;
        int acc1 = MapFoldl(n.Left, acc, f);
        int acc2 = f(acc1, n.Val);
        return MapFoldl(n.Right, acc2, f);
    }

    private abstract record QList;
    private sealed record QNil : QList;
    private sealed record QCons(string Word, int Dist, QList Tail) : QList;

    private static readonly QList EmptyQ = new QNil();

    private static QList ReverseQ(QList list)
    {
        QList acc = EmptyQ;
        QList cur = list;
        while (cur is QCons c)
        {
            acc = new QCons(c.Word, c.Dist, acc);
            cur = c.Tail;
        }
        return acc;
    }

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static IEnumerable<string> Neighbors(RBMap dict, string word) =>
        Enumerable.Range(0, 4).SelectMany(pos =>
        {
            char orig = word[pos];
            return Alphabet
                .Where(ch => ch != orig)
                .Select(ch =>
                {
                    char[] buf = word.ToCharArray();
                    buf[pos] = ch;
                    return new string(buf);
                })
                .Where(cand => MapMember(dict, cand));
        });

    private static RBMap Bfs(RBMap dict, string start)
    {
        QList front = new QCons(start, 0, EmptyQ);
        QList back = EmptyQ;
        RBMap dists = MapInsert(EmptyMap, start, 0);

        while (true)
        {
            if (front is QCons head)
            {
                int nextD = head.Dist + 1;
                (dists, back) = Neighbors(dict, head.Word).Aggregate(
                    (dists, back),
                    (st, nb) => MapMember(st.dists, nb)
                        ? st
                        : (MapInsert(st.dists, nb, nextD), new QCons(nb, nextD, st.back)));
                front = head.Tail;
            }
            else if (back is QNil)
            {
                return dists;
            }
            else
            {
                front = ReverseQ(back);
                back = EmptyQ;
            }
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size <= 0 ? 256 : size;
        var vocab = Enumerable.Range(0, n0)
            .Where(i => Mod(i * 7 + 3, 10) < 7 || i == 0 || i == n0 - 1)
            .Select(i => new string(new[]
            {
                Alphabet[Mod(i / 64, 4)],
                Alphabet[Mod(i / 16, 4)],
                Alphabet[Mod(i / 4, 4)],
                Alphabet[Mod(i, 4)]
            }))
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int nw = count > 0 ? Math.Min(count, vocab.Length) : vocab.Length;
            RBMap dict = vocab.Take(nw).Aggregate(EmptyMap, (acc, w) => MapInsert(acc, w, 1));
            RBMap dists = Bfs(dict, "aaaa");
            return MapFoldl(dists, 0, (acc, d) => Mod(acc * 31 + d + 1, ModVal));
        };
    }
}
