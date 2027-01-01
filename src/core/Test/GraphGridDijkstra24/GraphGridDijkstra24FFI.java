package ffi.Test.GraphGridDijkstra24;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphGridDijkstra24FFIFfi {
    private static final long MOD = 1_000_003L;
    private static final int INF = 1_000_000_000;

    private GraphGridDijkstra24FFIFfi() {}

    private sealed interface RBMap permits RBLeaf, RBNode {}

    private record RBLeaf() implements RBMap {}

    private record RBNode(boolean red, RBMap left, int key, int val, RBMap right) implements RBMap {}

    private static final RBMap LEAF = new RBLeaf();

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

    private static int mapGet(RBMap t, int k) {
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
        return INF;
    }

    // Persistent leftist min-heap keyed by distance.
    private sealed interface Heap permits HEmpty, HNode {}

    private record HEmpty() implements Heap {}

    private record HNode(int rank, int dist, int node, Heap left, Heap right) implements Heap {}

    private static final Heap EMPTY_HEAP = new HEmpty();

    private static int heapRank(Heap h) {
        return (h instanceof HNode n) ? n.rank() : 0;
    }

    private static Heap mkHeap(int d, int u, Heap a, Heap b) {
        int ra = heapRank(a);
        int rb = heapRank(b);
        if (ra >= rb) {
            return new HNode(rb + 1, d, u, a, b);
        }
        return new HNode(ra + 1, d, u, b, a);
    }

    private static Heap heapMerge(Heap h1, Heap h2) {
        if (!(h1 instanceof HNode n1)) {
            return h2;
        }
        if (!(h2 instanceof HNode n2)) {
            return h1;
        }
        if (n1.dist() <= n2.dist()) {
            return mkHeap(n1.dist(), n1.node(), n1.left(), heapMerge(n1.right(), h2));
        }
        return mkHeap(n2.dist(), n2.node(), n2.left(), heapMerge(h1, n2.right()));
    }

    private static Heap heapPush(Heap h, int d, int u) {
        return heapMerge(new HNode(1, d, u, EMPTY_HEAP, EMPTY_HEAP), h);
    }

    private static List<Integer> buildWeights(int side) {
        return IntStream.range(0, side * side)
            .mapToObj(i -> 1 + Math.floorMod(i * 29 + 13, 19))
            .toList();
    }

    private static int run(List<Integer> weights, int fixtureSize, int count) {
        int sz = Math.min(Math.max(0, count), fixtureSize);
        if (sz == 0) {
            return 0;
        }
        int total = sz * sz;
        int w0 = weights.get(0);
        RBMap dist = mapInsert(LEAF, 0, w0);
        Heap heap = heapPush(EMPTY_HEAP, w0, 0);

        while (heap instanceof HNode top) {
            int d = top.dist();
            int u = top.node();
            heap = heapMerge(top.left(), top.right());
            if (d > mapGet(dist, u)) {
                continue;
            }
            int r = u / sz;
            int c = u % sz;
            if (r > 0) {
                int v = u - sz;
                int nd = d + weights.get(v);
                if (nd < mapGet(dist, v)) {
                    dist = mapInsert(dist, v, nd);
                    heap = heapPush(heap, nd, v);
                }
            }
            if (r + 1 < sz) {
                int v = u + sz;
                int nd = d + weights.get(v);
                if (nd < mapGet(dist, v)) {
                    dist = mapInsert(dist, v, nd);
                    heap = heapPush(heap, nd, v);
                }
            }
            if (c > 0) {
                int v = u - 1;
                int nd = d + weights.get(v);
                if (nd < mapGet(dist, v)) {
                    dist = mapInsert(dist, v, nd);
                    heap = heapPush(heap, nd, v);
                }
            }
            if (c + 1 < sz) {
                int v = u + 1;
                int nd = d + weights.get(v);
                if (nd < mapGet(dist, v)) {
                    dist = mapInsert(dist, v, nd);
                    heap = heapPush(heap, nd, v);
                }
            }
        }

        long acc = 0L;
        for (int i = 0; i < total; i++) {
            acc = Math.floorMod(acc * 7L + mapGet(dist, i), MOD);
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int fixtureSize = Math.max(0, size);
        final List<Integer> weights = buildWeights(fixtureSize);
        return countObj -> {
            int count = (Integer) countObj;
            return run(weights, fixtureSize, count);
        };
    }
}
