package ffi.Test.MapOrderedOps1000;

import java.util.function.Function;

// Imperative native Java implementation (in-place mutable AVL ordered map); fixtures prepared once.
public final class MapOrderedOps1000FFICheatcodeFfi {
    private MapOrderedOps1000FFICheatcodeFfi() {}

    private static final class Node {
        int k;
        int v;
        byte h;
        Node l;
        Node r;

        Node(int k, int v) {
            this.k = k;
            this.v = v;
            this.h = 1;
        }
    }

    private static int mkKey(int i) {
        return (i * 7919 + 104729) % 100003;
    }

    private static byte ht(Node t) {
        return t == null ? 0 : t.h;
    }

    private static void upd(Node t) {
        byte hl = ht(t.l);
        byte hr = ht(t.r);
        t.h = (byte) ((hl > hr ? hl : hr) + 1);
    }

    private static Node rotR(Node y) {
        Node x = y.l;
        y.l = x.r;
        x.r = y;
        upd(y);
        upd(x);
        return x;
    }

    private static Node rotL(Node x) {
        Node y = x.r;
        x.r = y.l;
        y.l = x;
        upd(x);
        upd(y);
        return y;
    }

    private static Node bal(Node t) {
        upd(t);
        int d = ht(t.l) - ht(t.r);
        if (d > 1) {
            if (ht(t.l.l) < ht(t.l.r)) {
                t.l = rotL(t.l);
            }
            return rotR(t);
        }
        if (d < -1) {
            if (ht(t.r.r) < ht(t.r.l)) {
                t.r = rotR(t.r);
            }
            return rotL(t);
        }
        return t;
    }

    private static Node insert(Node t, int k, int v) {
        if (t == null) {
            return new Node(k, v);
        }
        if (k < t.k) {
            t.l = insert(t.l, k, v);
        } else if (k > t.k) {
            t.r = insert(t.r, k, v);
        } else {
            t.v = v;
            return t;
        }
        return bal(t);
    }

    private static Node popMin(Node t, Node[] outMin) {
        if (t.l == null) {
            outMin[0] = t;
            return t.r;
        }
        t.l = popMin(t.l, outMin);
        return bal(t);
    }

    private static Node delete(Node t, int k, Node[] outMin) {
        if (t == null) {
            return null;
        }
        if (k < t.k) {
            t.l = delete(t.l, k, outMin);
        } else if (k > t.k) {
            t.r = delete(t.r, k, outMin);
        } else {
            if (t.l == null) {
                return t.r;
            }
            if (t.r == null) {
                return t.l;
            }
            Node nr = popMin(t.r, outMin);
            Node mn = outMin[0];
            mn.l = t.l;
            mn.r = nr;
            return bal(mn);
        }
        return bal(t);
    }

    private static void accumulate(Node t, int[] acc) {
        if (t == null) {
            return;
        }
        accumulate(t.l, acc);
        acc[0] += t.v;
        acc[1] += 1;
        accumulate(t.r, acc);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] keys = new int[n];
        final int[] vals = new int[n];
        final int[] queries = new int[n];
        final int delCount = n / 4;
        final int[] deletes = new int[delCount];
        for (int i = 0; i < n; i++) {
            keys[i] = mkKey(i);
            vals[i] = i + 1;
            queries[i] = (i & 1) == 0 ? mkKey(i) : mkKey(i + n);
        }
        for (int i = 0; i < delCount; i++) {
            deletes[i] = mkKey(i * 4);
        }
        return ignored -> {
            Node root = null;
            for (int i = 0; i < n; i++) {
                root = insert(root, keys[i], vals[i]);
            }
            int lsum = 0;
            for (int i = 0; i < n; i++) {
                int k = queries[i];
                Node cur = root;
                while (cur != null) {
                    if (k < cur.k) {
                        cur = cur.l;
                    } else if (k > cur.k) {
                        cur = cur.r;
                    } else {
                        lsum += cur.v;
                        break;
                    }
                }
            }
            Node[] tmp = new Node[1];
            for (int i = 0; i < delCount; i++) {
                root = delete(root, deletes[i], tmp);
            }
            int[] rem = new int[2];
            accumulate(root, rem);
            return lsum + rem[0] + rem[1];
        };
    }
}
