package ffi.Test.GraphHuffmanTree1000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphHuffmanTree1000FFIFfi {
    private static final long MOD = 1_000_003L;

    private GraphHuffmanTree1000FFIFfi() {}

    private sealed interface HTree permits HLeaf, HNode {
        int weight();
    }

    private record HLeaf(int weight, int sym) implements HTree {}

    private record HNode(int weight, HTree left, HTree right) implements HTree {}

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

    private static RBMap insInc(RBMap t, int k) {
        if (t instanceof RBNode n) {
            if (k < n.key()) {
                return balance(n.red(), insInc(n.left(), k), n.key(), n.val(), n.right());
            }
            if (k > n.key()) {
                return balance(n.red(), n.left(), n.key(), n.val(), insInc(n.right(), k));
            }
            return new RBNode(n.red(), n.left(), k, n.val() + 1, n.right());
        }
        return new RBNode(true, LEAF, k, 1, LEAF);
    }

    private static RBMap mapInc(RBMap t, int k) {
        RBMap res = insInc(t, k);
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
        return 0;
    }

    // Persistent leftist min-heap ordered by Huffman tree weight.
    private sealed interface Heap permits HEmpty, HeapNode {}

    private record HEmpty() implements Heap {}

    private record HeapNode(int rank, HTree tree, Heap left, Heap right) implements Heap {}

    private static final Heap EMPTY_HEAP = new HEmpty();

    private static int heapRank(Heap h) {
        return (h instanceof HeapNode n) ? n.rank() : 0;
    }

    private static Heap mkHeap(HTree val, Heap a, Heap b) {
        int ra = heapRank(a);
        int rb = heapRank(b);
        if (ra >= rb) {
            return new HeapNode(rb + 1, val, a, b);
        }
        return new HeapNode(ra + 1, val, b, a);
    }

    private static Heap heapMerge(Heap h1, Heap h2) {
        if (!(h1 instanceof HeapNode n1)) {
            return h2;
        }
        if (!(h2 instanceof HeapNode n2)) {
            return h1;
        }
        if (n1.tree().weight() <= n2.tree().weight()) {
            return mkHeap(n1.tree(), n1.left(), heapMerge(n1.right(), h2));
        }
        return mkHeap(n2.tree(), n2.left(), heapMerge(h1, n2.right()));
    }

    private static Heap heapPush(Heap h, HTree t) {
        return heapMerge(new HeapNode(1, t, EMPTY_HEAP, EMPTY_HEAP), h);
    }

    private static HTree buildTree(Heap heap) {
        Heap cur = heap;
        while (true) {
            if (!(cur instanceof HeapNode n1)) {
                return new HLeaf(0, 0);
            }
            HTree a = n1.tree();
            Heap h1 = heapMerge(n1.left(), n1.right());
            if (!(h1 instanceof HeapNode n2)) {
                return a;
            }
            HTree b = n2.tree();
            Heap h2 = heapMerge(n2.left(), n2.right());
            HTree combined = new HNode(a.weight() + b.weight(), a, b);
            cur = heapPush(h2, combined);
        }
    }

    private static long weightedDepthSum(long depth, HTree t) {
        if (t instanceof HLeaf leaf) {
            return Math.floorMod((long) leaf.weight() * depth + leaf.sym(), MOD);
        }
        HNode node = (HNode) t;
        return Math.floorMod(
            weightedDepthSum(depth + 1L, node.left()) + weightedDepthSum(depth + 1L, node.right()),
            MOD
        );
    }

    private static List<Integer> buildSyms(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> Math.floorMod(i * 37 + 11, 256))
            .toList();
    }

    private static int run(List<Integer> syms, int count) {
        int k = Math.min(Math.max(0, count), syms.size());
        RBMap freqs = LEAF;
        for (int i = 0; i < k; i++) {
            freqs = mapInc(freqs, syms.get(i));
        }
        Heap heap = EMPTY_HEAP;
        for (int sym = 0; sym < 256; sym++) {
            int w = mapGet(freqs, sym);
            if (w > 0) {
                heap = heapPush(heap, new HLeaf(w, sym));
            }
        }
        HTree tree = buildTree(heap);
        long acc = weightedDepthSum(0L, tree);
        for (int sym = 0; sym < 256; sym++) {
            acc = Math.floorMod(acc * 3L + mapGet(freqs, sym), MOD);
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> syms = buildSyms(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(syms, count);
        };
    }
}
