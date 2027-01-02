// FP-style native implementation (persistent AVL ordered map); preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.MapOrderedOps1000FFI;

public static class FFI
{
    private sealed record Node(int K, int V, Node L, Node R, int H);

    private static int MkKey(int i) => (i * 7919 + 104729) % 100003;

    private static int Ht(Node t) => t is null ? 0 : t.H;

    private static Node Mk(int k, int v, Node l, Node r) =>
        new Node(k, v, l, r, 1 + Math.Max(Ht(l), Ht(r)));

    private static Node RotR(Node n)
    {
        Node l = n.L;
        return Mk(l.K, l.V, l.L, Mk(n.K, n.V, l.R, n.R));
    }

    private static Node RotL(Node n)
    {
        Node r = n.R;
        return Mk(r.K, r.V, Mk(n.K, n.V, n.L, r.L), r.R);
    }

    private static Node Bal(int k, int v, Node l, Node r)
    {
        int d = Ht(l) - Ht(r);
        if (d > 1)
        {
            if (Ht(l.L) >= Ht(l.R)) return RotR(Mk(k, v, l, r));
            return RotR(Mk(k, v, RotL(l), r));
        }
        if (d < -1)
        {
            if (Ht(r.R) >= Ht(r.L)) return RotL(Mk(k, v, l, r));
            return RotL(Mk(k, v, l, RotR(r)));
        }
        return Mk(k, v, l, r);
    }

    private static Node Ins(Node t, int k, int v)
    {
        if (t is null) return Mk(k, v, null, null);
        if (k < t.K) return Bal(t.K, t.V, Ins(t.L, k, v), t.R);
        if (k > t.K) return Bal(t.K, t.V, t.L, Ins(t.R, k, v));
        return Mk(k, v, t.L, t.R);
    }

    private static int Lookup(Node t, int k)
    {
        Node c = t;
        while (c is not null)
        {
            if (k < c.K) c = c.L;
            else if (k > c.K) c = c.R;
            else return c.V;
        }
        return 0;
    }

    private static (int K, int V, Node Tree) PopMin(Node t)
    {
        if (t.L is null) return (t.K, t.V, t.R);
        var (mk0, mv0, nl) = PopMin(t.L);
        return (mk0, mv0, Bal(t.K, t.V, nl, t.R));
    }

    private static Node Del(Node t, int k)
    {
        if (t is null) return null;
        if (k < t.K) return Bal(t.K, t.V, Del(t.L, k), t.R);
        if (k > t.K) return Bal(t.K, t.V, t.L, Del(t.R, k));
        if (t.L is null) return t.R;
        if (t.R is null) return t.L;
        var (mk0, mv0, nr) = PopMin(t.R);
        return Bal(mk0, mv0, t.L, nr);
    }

    private static (int Sum, int Size) SumSize(Node t)
    {
        if (t is null) return (0, 0);
        var (ls, lc) = SumSize(t.L);
        var (rs, rc) = SumSize(t.R);
        return (unchecked(ls + t.V + rs), lc + 1 + rc);
    }

    public static Func<object, object> MakeAction(int size)
    {
        (int K, int V)[] pairs = Enumerable.Range(0, size).Select(i => (MkKey(i), i + 1)).ToArray();
        int[] queries = Enumerable.Range(0, size).Select(i => i % 2 == 0 ? MkKey(i) : MkKey(i + size)).ToArray();
        int[] deletes = Enumerable.Range(0, size >> 2).Select(i => MkKey(i * 4)).ToArray();
        return countObj =>
        {
            _ = (int)countObj;
            Node m0 = pairs.Aggregate((Node)null, (m, p) => Ins(m, p.K, p.V));
            int lsum = queries.Aggregate(0, (acc, k) => unchecked(acc + Lookup(m0, k)));
            Node m1 = deletes.Aggregate(m0, Del);
            var (rsum, sz) = SumSize(m1);
            return unchecked(lsum + rsum + sz);
        };
    }
}
