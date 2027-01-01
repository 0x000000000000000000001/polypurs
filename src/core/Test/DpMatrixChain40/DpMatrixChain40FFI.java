package ffi.Test.DpMatrixChain40;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DpMatrixChain40FFIFfi {
    private static final int MOD = 1_000_003;

    private DpMatrixChain40FFIFfi() {}

    private enum Color {
        RED,
        BLACK
    }

    private sealed interface RBMap permits Leaf, Node {}

    private record Leaf() implements RBMap {}

    private record Node(Color color, RBMap left, int key, int val, RBMap right) implements RBMap {}

    private static final RBMap LEAF = new Leaf();

    private static RBMap balance(Color c, RBMap l, int k, int v, RBMap r) {
        if (c == Color.BLACK) {
            if (l instanceof Node ln && ln.color() == Color.RED) {
                if (ln.left() instanceof Node lln && lln.color() == Color.RED) {
                    return new Node(
                        Color.RED,
                        new Node(Color.BLACK, lln.left(), lln.key(), lln.val(), lln.right()),
                        ln.key(),
                        ln.val(),
                        new Node(Color.BLACK, ln.right(), k, v, r)
                    );
                }
                if (ln.right() instanceof Node lrn && lrn.color() == Color.RED) {
                    return new Node(
                        Color.RED,
                        new Node(Color.BLACK, ln.left(), ln.key(), ln.val(), lrn.left()),
                        lrn.key(),
                        lrn.val(),
                        new Node(Color.BLACK, lrn.right(), k, v, r)
                    );
                }
            }
            if (r instanceof Node rn && rn.color() == Color.RED) {
                if (rn.left() instanceof Node rln && rln.color() == Color.RED) {
                    return new Node(
                        Color.RED,
                        new Node(Color.BLACK, l, k, v, rln.left()),
                        rln.key(),
                        rln.val(),
                        new Node(Color.BLACK, rln.right(), rn.key(), rn.val(), rn.right())
                    );
                }
                if (rn.right() instanceof Node rrn && rrn.color() == Color.RED) {
                    return new Node(
                        Color.RED,
                        new Node(Color.BLACK, l, k, v, rn.left()),
                        rn.key(),
                        rn.val(),
                        new Node(Color.BLACK, rrn.left(), rrn.key(), rrn.val(), rrn.right())
                    );
                }
            }
        }
        return new Node(c, l, k, v, r);
    }

    private static RBMap ins(RBMap t, int k, int v) {
        if (t instanceof Leaf) {
            return new Node(Color.RED, LEAF, k, v, LEAF);
        }
        Node tn = (Node) t;
        if (k < tn.key()) {
            return balance(tn.color(), ins(tn.left(), k, v), tn.key(), tn.val(), tn.right());
        }
        if (k > tn.key()) {
            return balance(tn.color(), tn.left(), tn.key(), tn.val(), ins(tn.right(), k, v));
        }
        return new Node(tn.color(), tn.left(), k, v, tn.right());
    }

    private static RBMap mapInsert(RBMap t, int k, int v) {
        RBMap res = ins(t, k, v);
        if (res instanceof Node rn) {
            return new Node(Color.BLACK, rn.left(), rn.key(), rn.val(), rn.right());
        }
        return res;
    }

    private static int mapGet(RBMap t, int k) {
        if (t instanceof Node tn) {
            if (k < tn.key()) {
                return mapGet(tn.left(), k);
            }
            if (k > tn.key()) {
                return mapGet(tn.right(), k);
            }
            return tn.val();
        }
        return 0;
    }

    private static List<Integer> buildDims(int size) {
        int n = Math.max(0, size);
        return IntStream.rangeClosed(0, n)
            .mapToObj(i -> 5 + Math.floorMod(i * 17 + 11, 43))
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> dims = buildDims(size);
        return countObj -> {
            int maxN = Math.max(0, dims.size() - 1);
            int n = Math.min(Math.max(0, (Integer) countObj), maxN);
            if (n <= 1) {
                return 0;
            }
            RBMap dp = LEAF;
            for (int chainLen = 2; chainLen <= n; chainLen++) {
                int maxI = n - chainLen;
                for (int i = 0; i <= maxI; i++) {
                    int j = i + chainLen - 1;
                    int di = dims.get(i);
                    int dj1 = dims.get(j + 1);
                    int best = 1_000_000_000;
                    for (int k = i; k < j; k++) {
                        int leftCost = i == k ? 0 : mapGet(dp, i * n + k);
                        int rightCost = k + 1 == j ? 0 : mapGet(dp, (k + 1) * n + j);
                        int cost = leftCost + rightCost + di * dims.get(k + 1) * dj1;
                        if (cost < best) {
                            best = cost;
                        }
                    }
                    dp = mapInsert(dp, i * n + j, best);
                }
            }
            return Math.floorMod(mapGet(dp, n - 1), MOD);
        };
    }
}
