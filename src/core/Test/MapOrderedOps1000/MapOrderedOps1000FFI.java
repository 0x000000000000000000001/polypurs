package ffi.Test.MapOrderedOps1000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (persistent AVL ordered map); fixtures prepared once.
public final class MapOrderedOps1000FFIFfi {
    private MapOrderedOps1000FFIFfi() {}

    private record Pair(int key, int val) {}
    private record Node(int k, int v, int h, Node l, Node r) {}
    private record PopMin(int k, int v, Node rest) {}
    private record SumSize(int sum, int size) {}

    private static int mkKey(int i) {
        return (i * 7919 + 104729) % 100003;
    }

    private static int ht(Node t) {
        return t == null ? 0 : t.h();
    }

    private static Node mk(int k, int v, Node l, Node r) {
        int hl = ht(l);
        int hr = ht(r);
        return new Node(k, v, 1 + Math.max(hl, hr), l, r);
    }

    private static Node rotR(Node n) {
        Node l = n.l();
        return mk(l.k(), l.v(), l.l(), mk(n.k(), n.v(), l.r(), n.r()));
    }

    private static Node rotL(Node n) {
        Node r = n.r();
        return mk(r.k(), r.v(), mk(n.k(), n.v(), n.l(), r.l()), r.r());
    }

    private static Node bal(int k, int v, Node l, Node r) {
        int d = ht(l) - ht(r);
        if (d > 1) {
            if (ht(l.l()) >= ht(l.r())) {
                return rotR(mk(k, v, l, r));
            }
            return rotR(mk(k, v, rotL(l), r));
        }
        if (d < -1) {
            if (ht(r.r()) >= ht(r.l())) {
                return rotL(mk(k, v, l, r));
            }
            return rotL(mk(k, v, l, rotR(r)));
        }
        return mk(k, v, l, r);
    }

    private static Node insert(Node t, int k, int v) {
        if (t == null) {
            return mk(k, v, null, null);
        }
        if (k < t.k()) {
            return bal(t.k(), t.v(), insert(t.l(), k, v), t.r());
        }
        if (k > t.k()) {
            return bal(t.k(), t.v(), t.l(), insert(t.r(), k, v));
        }
        return mk(k, v, t.l(), t.r());
    }

    private static int lookup(Node t, int k) {
        Node cur = t;
        while (cur != null) {
            if (k < cur.k()) {
                cur = cur.l();
            } else if (k > cur.k()) {
                cur = cur.r();
            } else {
                return cur.v();
            }
        }
        return 0;
    }

    private static PopMin popMin(Node t) {
        if (t.l() == null) {
            return new PopMin(t.k(), t.v(), t.r());
        }
        PopMin p = popMin(t.l());
        return new PopMin(p.k(), p.v(), bal(t.k(), t.v(), p.rest(), t.r()));
    }

    private static Node delete(Node t, int k) {
        if (t == null) {
            return null;
        }
        if (k < t.k()) {
            return bal(t.k(), t.v(), delete(t.l(), k), t.r());
        }
        if (k > t.k()) {
            return bal(t.k(), t.v(), t.l(), delete(t.r(), k));
        }
        if (t.l() == null) {
            return t.r();
        }
        if (t.r() == null) {
            return t.l();
        }
        PopMin p = popMin(t.r());
        return bal(p.k(), p.v(), t.l(), p.rest());
    }

    private static SumSize sumSize(Node t) {
        if (t == null) {
            return new SumSize(0, 0);
        }
        SumSize l = sumSize(t.l());
        SumSize r = sumSize(t.r());
        return new SumSize(l.sum() + t.v() + r.sum(), l.size() + 1 + r.size());
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Pair> pairs = IntStream.range(0, n)
            .mapToObj(i -> new Pair(mkKey(i), i + 1))
            .toList();
        final List<Integer> queries = IntStream.range(0, n)
            .mapToObj(i -> (i % 2 == 0) ? mkKey(i) : mkKey(i + n))
            .toList();
        final List<Integer> deletes = IntStream.range(0, n / 4)
            .mapToObj(i -> mkKey(i * 4))
            .toList();
        return ignored -> {
            Node m0 = null;
            for (Pair p : pairs) {
                m0 = insert(m0, p.key(), p.val());
            }
            final Node built = m0;
            int lsum = queries.stream().mapToInt(k -> lookup(built, k)).sum();
            Node m1 = built;
            for (int k : deletes) {
                m1 = delete(m1, k);
            }
            SumSize rem = sumSize(m1);
            return lsum + rem.sum() + rem.size();
        };
    }
}
