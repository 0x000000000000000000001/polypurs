package ffi.Test.PerceusRBTreeCk2000;

import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusRBTreeCk2000FFIFfi {
    private static final int MOD = 1_000_003;

    private PerceusRBTreeCk2000FFIFfi() {}

    private enum Color {
        RED,
        BLACK
    }

    private sealed interface Tree permits Leaf, Node {}

    private record Leaf() implements Tree {}

    private record Node(Color color, Tree left, int key, int val, Tree right) implements Tree {}

    private sealed interface SnapList permits Nil, Cons {}

    private record Nil() implements SnapList {}

    private record Cons(Tree head, SnapList tail) implements SnapList {}

    private static final Tree LEAF = new Leaf();
    private static final SnapList NIL = new Nil();

    private static boolean isRed(Tree t) {
        return t instanceof Node n && n.color() == Color.RED;
    }

    private static Tree balance1(int kv, int vv, Tree t, Tree x) {
        if (x instanceof Node xn) {
            if (xn.left() instanceof Node ll && ll.color() == Color.RED) {
                return new Node(
                    Color.RED,
                    new Node(Color.BLACK, ll.left(), ll.key(), ll.val(), ll.right()),
                    xn.key(),
                    xn.val(),
                    new Node(Color.BLACK, xn.right(), kv, vv, t)
                );
            }
            if (xn.right() instanceof Node lr && lr.color() == Color.RED) {
                return new Node(
                    Color.RED,
                    new Node(Color.BLACK, xn.left(), xn.key(), xn.val(), lr.left()),
                    lr.key(),
                    lr.val(),
                    new Node(Color.BLACK, lr.right(), kv, vv, t)
                );
            }
            return new Node(
                Color.BLACK,
                new Node(Color.RED, xn.left(), xn.key(), xn.val(), xn.right()),
                kv,
                vv,
                t
            );
        }
        return LEAF;
    }

    private static Tree balance2(Tree t, int kv, int vv, Tree x) {
        if (x instanceof Node xn) {
            if (xn.left() instanceof Node rl && rl.color() == Color.RED) {
                return new Node(
                    Color.RED,
                    new Node(Color.BLACK, t, kv, vv, rl.left()),
                    rl.key(),
                    rl.val(),
                    new Node(Color.BLACK, rl.right(), xn.key(), xn.val(), xn.right())
                );
            }
            if (xn.right() instanceof Node rr && rr.color() == Color.RED) {
                return new Node(
                    Color.RED,
                    new Node(Color.BLACK, t, kv, vv, xn.left()),
                    xn.key(),
                    xn.val(),
                    new Node(Color.BLACK, rr.left(), rr.key(), rr.val(), rr.right())
                );
            }
            return new Node(
                Color.BLACK,
                t,
                kv,
                vv,
                new Node(Color.RED, xn.left(), xn.key(), xn.val(), xn.right())
            );
        }
        return LEAF;
    }

    private static Tree ins(Tree t, int kx, int vx) {
        if (t instanceof Leaf) {
            return new Node(Color.RED, LEAF, kx, vx, LEAF);
        }
        Node tn = (Node) t;
        if (tn.color() == Color.RED) {
            if (kx < tn.key()) {
                return new Node(Color.RED, ins(tn.left(), kx, vx), tn.key(), tn.val(), tn.right());
            }
            if (tn.key() < kx) {
                return new Node(Color.RED, tn.left(), tn.key(), tn.val(), ins(tn.right(), kx, vx));
            }
            return new Node(Color.RED, tn.left(), kx, vx, tn.right());
        }
        if (kx < tn.key()) {
            if (isRed(tn.left())) {
                return balance1(tn.key(), tn.val(), tn.right(), ins(tn.left(), kx, vx));
            }
            return new Node(Color.BLACK, ins(tn.left(), kx, vx), tn.key(), tn.val(), tn.right());
        }
        if (tn.key() < kx) {
            if (isRed(tn.right())) {
                return balance2(tn.left(), tn.key(), tn.val(), ins(tn.right(), kx, vx));
            }
            return new Node(Color.BLACK, tn.left(), tn.key(), tn.val(), ins(tn.right(), kx, vx));
        }
        return new Node(Color.BLACK, tn.left(), kx, vx, tn.right());
    }

    private static Tree setBlack(Tree t) {
        if (t instanceof Node tn) {
            return new Node(Color.BLACK, tn.left(), tn.key(), tn.val(), tn.right());
        }
        return t;
    }

    private static Tree insert(Tree t, int k, int v) {
        if (isRed(t)) {
            return setBlack(ins(t, k, v));
        }
        return ins(t, k, v);
    }

    private static int findVal(Tree t, int k) {
        if (t instanceof Node tn) {
            if (k < tn.key()) {
                return findVal(tn.left(), k);
            }
            if (tn.key() < k) {
                return findVal(tn.right(), k);
            }
            return tn.val();
        }
        return 0;
    }

    private static int lookupSum(Tree t, int i, int stride, int acc) {
        if (i <= 0) {
            return acc;
        }
        int v = findVal(t, Math.floorMod(i * stride, 2000));
        return lookupSum(t, i - 1, stride, Math.floorMod(acc + v, MOD));
    }

    private static SnapList buildCheckpoints(int n) {
        Tree t = LEAF;
        SnapList acc = NIL;
        for (int i = 0; i < n; i++) {
            int key = Math.floorMod(i * 37 + 13, n);
            int val = Math.floorMod(i * 7 + 1, 997);
            t = insert(t, key, val);
            if (Math.floorMod(i, 5) == 0) {
                acc = new Cons(t, acc);
            }
        }
        return new Cons(t, acc);
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = (Integer) countObj;
            if (count <= 0) {
                return 0;
            }
            SnapList snapshots = buildCheckpoints(count);
            long total = 0;
            SnapList cur = snapshots;
            while (cur instanceof Cons cons) {
                total = Math.floorMod(total * 3 + lookupSum(cons.head(), 12, 167, 0), MOD);
                cur = cons.tail();
            }
            return (int) total;
        };
    }
}
