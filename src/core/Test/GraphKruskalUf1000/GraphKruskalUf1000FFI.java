package ffi.Test.GraphKruskalUf1000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;
import java.util.stream.Stream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphKruskalUf1000FFIFfi {
    private static final long MOD = 1_000_003L;

    private GraphKruskalUf1000FFIFfi() {}

    private record Edge(int u, int v, int w) {}

    private sealed interface RBMap permits RBLeaf, RBNode {}

    private record RBLeaf() implements RBMap {}

    private record RBNode(boolean red, RBMap left, int key, int val, RBMap right) implements RBMap {}

    private static final RBMap LEAF = new RBLeaf();

    private record FindResult(int root, RBMap parent) {}

    private static RBMap balance(boolean red, RBMap l, int k, int v, RBMap r) {
        if (!red) {
            if (l instanceof RBNode ln && ln.red()) {
                if (ln.left() instanceof RBNode ll && ll.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, ll.left(), ll.key(), ll.val(), ll.right()),
                        ln.key(),
                        ln.val(),
                        new RBNode(false, ln.right(), k, v, r)
                    );
                }
                if (ln.right() instanceof RBNode lr && lr.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, ln.left(), ln.key(), ln.val(), lr.left()),
                        lr.key(),
                        lr.val(),
                        new RBNode(false, lr.right(), k, v, r)
                    );
                }
            }
            if (r instanceof RBNode rn && rn.red()) {
                if (rn.left() instanceof RBNode rl && rl.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, l, k, v, rl.left()),
                        rl.key(),
                        rl.val(),
                        new RBNode(false, rl.right(), rn.key(), rn.val(), rn.right())
                    );
                }
                if (rn.right() instanceof RBNode rr && rr.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, l, k, v, rn.left()),
                        rn.key(),
                        rn.val(),
                        new RBNode(false, rr.left(), rr.key(), rr.val(), rr.right())
                    );
                }
            }
        }
        return new RBNode(red, l, k, v, r);
    }

    private static RBMap ins(RBMap t, int k, int v) {
        if (t instanceof RBNode n) {
            if (k < n.key()) {
                return balance(n.red(), ins(n.left(), k, v), n.key(), n.val(), n.right());
            }
            if (k > n.key()) {
                return balance(n.red(), n.left(), n.key(), n.val(), ins(n.right(), k, v));
            }
            return new RBNode(n.red(), n.left(), k, v, n.right());
        }
        return new RBNode(true, LEAF, k, v, LEAF);
    }

    private static RBMap mapInsert(RBMap t, int k, int v) {
        RBMap res = ins(t, k, v);
        if (res instanceof RBNode n) {
            return new RBNode(false, n.left(), n.key(), n.val(), n.right());
        }
        return res;
    }

    private static int mapGetOr(RBMap t, int k, int def) {
        RBMap cur = t;
        while (cur instanceof RBNode n) {
            if (k < n.key()) {
                cur = n.left();
            } else if (k > n.key()) {
                cur = n.right();
            } else {
                return n.val();
            }
        }
        return def;
    }

    private static List<Edge> mergeSort(List<Edge> edges) {
        int len = edges.size();
        if (len <= 1) {
            return edges;
        }
        int mid = len / 2;
        List<Edge> left = mergeSort(edges.subList(0, mid));
        List<Edge> right = mergeSort(edges.subList(mid, len));
        List<Edge> out = new ArrayList<>(len);
        int i = 0;
        int j = 0;
        while (i < left.size() && j < right.size()) {
            if (left.get(i).w() <= right.get(j).w()) {
                out.add(left.get(i++));
            } else {
                out.add(right.get(j++));
            }
        }
        while (i < left.size()) {
            out.add(left.get(i++));
        }
        while (j < right.size()) {
            out.add(right.get(j++));
        }
        return List.copyOf(out);
    }

    private static FindResult findRoot(int x, RBMap parent) {
        int p = mapGetOr(parent, x, x);
        if (p == x) {
            return new FindResult(x, parent);
        }
        FindResult r = findRoot(p, parent);
        RBMap nextParent = (r.root() == p) ? r.parent() : mapInsert(r.parent(), x, r.root());
        return new FindResult(r.root(), nextParent);
    }

    private static List<Edge> buildEdges(int n) {
        if (n <= 0) {
            return List.of();
        }
        return IntStream.range(0, n)
            .boxed()
            .flatMap(u -> Stream.of(
                new Edge(u, Math.floorMod(u + 1, n), 1 + Math.floorMod(u * 17 + 3, 997)),
                new Edge(u, Math.floorMod(u * 7 + 13, n), 1 + Math.floorMod(u * 31 + 11, 997)),
                new Edge(u, Math.floorMod(u * 13 + 29, n), 1 + Math.floorMod(u * 47 + 5, 997))
            ))
            .toList();
    }

    private static int run(List<Edge> edges, int fixtureN, int count) {
        int n = Math.min(Math.max(0, count), fixtureN);
        if (n <= 1) {
            return 0;
        }
        int m = Math.min(n * 3, edges.size());
        List<Edge> sorted = mergeSort(edges.subList(0, m));
        RBMap parent = LEAF;
        RBMap rank = LEAF;
        int taken = 0;
        long total = 0L;
        for (Edge e : sorted) {
            if (taken >= n - 1) {
                break;
            }
            if (e.u() >= n || e.v() >= n) {
                continue;
            }
            FindResult ru = findRoot(e.u(), parent);
            FindResult rv = findRoot(e.v(), ru.parent());
            parent = rv.parent();
            if (ru.root() != rv.root()) {
                int rku = mapGetOr(rank, ru.root(), 0);
                int rkv = mapGetOr(rank, rv.root(), 0);
                if (rku < rkv) {
                    parent = mapInsert(parent, ru.root(), rv.root());
                } else if (rku > rkv) {
                    parent = mapInsert(parent, rv.root(), ru.root());
                } else {
                    parent = mapInsert(parent, rv.root(), ru.root());
                    rank = mapInsert(rank, ru.root(), rku + 1);
                }
                taken++;
                total = Math.floorMod(total + e.w(), MOD);
            }
        }
        return (int) Math.floorMod(total * 13L + taken, MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int nv = Math.max(0, size);
        final List<Edge> edges = buildEdges(nv);
        return countObj -> {
            int count = (Integer) countObj;
            return run(edges, nv, count);
        };
    }
}
