package ffi.Test.TextJsonDiff200;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (persistent AVL maps and ADT diff); fixtures are prepared once in makeAction.
public final class TextJsonDiff200FFIFfi {
    private TextJsonDiff200FFIFfi() {}

    private record Entry<K, V>(K key, V val) {}

    private record Node<K, V>(K key, V val, int height, int size, Node<K, V> left, Node<K, V> right) {}

    private record AvlMap<K extends Comparable<K>, V>(Node<K, V> root) {
        static <K extends Comparable<K>, V> AvlMap<K, V> empty() {
            return new AvlMap<>(null);
        }

        private static <K, V> int height(Node<K, V> n) {
            return n == null ? 0 : n.height();
        }

        private static <K, V> int size(Node<K, V> n) {
            return n == null ? 0 : n.size();
        }

        private static <K, V> Node<K, V> mk(K key, V val, Node<K, V> left, Node<K, V> right) {
            int h = 1 + Math.max(height(left), height(right));
            int s = 1 + size(left) + size(right);
            return new Node<>(key, val, h, s, left, right);
        }

        private static <K, V> Node<K, V> rotRight(Node<K, V> y) {
            Node<K, V> x = y.left();
            Node<K, V> newY = mk(y.key(), y.val(), x.right(), y.right());
            return mk(x.key(), x.val(), x.left(), newY);
        }

        private static <K, V> Node<K, V> rotLeft(Node<K, V> x) {
            Node<K, V> y = x.right();
            Node<K, V> newX = mk(x.key(), x.val(), x.left(), y.left());
            return mk(y.key(), y.val(), newX, y.right());
        }

        private static <K, V> Node<K, V> balance(K key, V val, Node<K, V> left, Node<K, V> right) {
            int bf = height(left) - height(right);
            if (bf > 1) {
                if (height(left.left()) < height(left.right())) {
                    return rotRight(mk(key, val, rotLeft(left), right));
                }
                return rotRight(mk(key, val, left, right));
            }
            if (bf < -1) {
                if (height(right.right()) < height(right.left())) {
                    return rotLeft(mk(key, val, left, rotRight(right)));
                }
                return rotLeft(mk(key, val, left, right));
            }
            return mk(key, val, left, right);
        }

        private static <K extends Comparable<K>, V> Node<K, V> insertNode(Node<K, V> node, K key, V val) {
            if (node == null) {
                return mk(key, val, null, null);
            }
            int cmp = key.compareTo(node.key());
            if (cmp < 0) {
                return balance(node.key(), node.val(), insertNode(node.left(), key, val), node.right());
            }
            if (cmp > 0) {
                return balance(node.key(), node.val(), node.left(), insertNode(node.right(), key, val));
            }
            return mk(key, val, node.left(), node.right());
        }

        AvlMap<K, V> insert(K key, V val) {
            return new AvlMap<>(insertNode(root, key, val));
        }

        V lookup(K key) {
            Node<K, V> cur = root;
            while (cur != null) {
                int cmp = key.compareTo(cur.key());
                if (cmp < 0) {
                    cur = cur.left();
                } else if (cmp > 0) {
                    cur = cur.right();
                } else {
                    return cur.val();
                }
            }
            return null;
        }

        int len() {
            return size(root);
        }

        private static <K, V> void collect(Node<K, V> node, List<Entry<K, V>> out) {
            if (node == null) {
                return;
            }
            collect(node.left(), out);
            out.add(new Entry<>(node.key(), node.val()));
            collect(node.right(), out);
        }

        List<Entry<K, V>> entries() {
            List<Entry<K, V>> out = new ArrayList<>(len());
            collect(root, out);
            return out;
        }
    }

    private sealed interface JVal permits JNull, JBool, JInt, JStr, JArr, JObj {}

    private record JNull() implements JVal {}
    private record JBool(boolean value) implements JVal {}
    private record JInt(int value) implements JVal {}
    private record JStr(String value) implements JVal {}
    private record JArr(List<JVal> items) implements JVal {}
    private record JObj(AvlMap<String, JVal> map) implements JVal {}

    private static final JNull J_NULL = new JNull();

    private sealed interface Patch permits Added, Removed, Changed, Nested {}

    private record Added(String key, JVal val) implements Patch {}
    private record Removed(String key) implements Patch {}
    private record Changed(String key, JVal val) implements Patch {}
    private record Nested(String key, List<Patch> patches) implements Patch {}

    private static boolean eqJVal(JVal a, JVal b) {
        if (a == b) {
            return true;
        }
        if (a instanceof JNull && b instanceof JNull) {
            return true;
        }
        if (a instanceof JBool x && b instanceof JBool y) {
            return x.value() == y.value();
        }
        if (a instanceof JInt x && b instanceof JInt y) {
            return x.value() == y.value();
        }
        if (a instanceof JStr x && b instanceof JStr y) {
            return Objects.equals(x.value(), y.value());
        }
        if (a instanceof JArr x && b instanceof JArr y) {
            List<JVal> xa = x.items();
            List<JVal> yb = y.items();
            if (xa.size() != yb.size()) {
                return false;
            }
            for (int i = 0; i < xa.size(); i++) {
                if (!eqJVal(xa.get(i), yb.get(i))) {
                    return false;
                }
            }
            return true;
        }
        if (a instanceof JObj x && b instanceof JObj y) {
            if (x.map().len() != y.map().len()) {
                return false;
            }
            List<Entry<String, JVal>> ea = x.map().entries();
            List<Entry<String, JVal>> eb = y.map().entries();
            for (int i = 0; i < ea.size(); i++) {
                if (!ea.get(i).key().equals(eb.get(i).key()) || !eqJVal(ea.get(i).val(), eb.get(i).val())) {
                    return false;
                }
            }
            return true;
        }
        return false;
    }

    private static List<Patch> diffObj(AvlMap<String, JVal> a, AvlMap<String, JVal> b) {
        List<Patch> acc = new ArrayList<>();
        for (Entry<String, JVal> e : a.entries()) {
            String k = e.key();
            JVal va = e.val();
            JVal vb = b.lookup(k);
            if (vb == null) {
                acc.add(new Removed(k));
            } else if (!eqJVal(va, vb)) {
                if (va instanceof JObj oa && vb instanceof JObj ob) {
                    List<Patch> sub = diffObj(oa.map(), ob.map());
                    if (!sub.isEmpty()) {
                        acc.add(new Nested(k, sub));
                    }
                } else {
                    acc.add(new Changed(k, vb));
                }
            }
        }
        for (Entry<String, JVal> e : b.entries()) {
            if (a.lookup(e.key()) == null) {
                acc.add(new Added(e.key(), e.val()));
            }
        }
        return List.copyOf(acc);
    }

    private static long scorePatch(Patch p) {
        if (p instanceof Added) {
            return 3L;
        }
        if (p instanceof Removed) {
            return 5L;
        }
        if (p instanceof Changed ch) {
            JVal v = ch.val();
            if (v instanceof JInt n) {
                return 7L + Math.floorMod(n.value(), 19);
            }
            if (v instanceof JBool b) {
                return b.value() ? 11L : 13L;
            }
            return 17L;
        }
        Nested nest = (Nested) p;
        long acc = 1L;
        for (Patch sub : nest.patches()) {
            acc = (acc * 3L + scorePatch(sub)) % 1_000_003L;
        }
        return acc;
    }

    private static AvlMap<String, JVal> mkNode(int variant, int i) {
        AvlMap<String, JVal> meta = AvlMap.<String, JVal>empty()
            .insert("ver", new JInt(1 + ((variant == 1 && i % 4 == 0) ? 1 : 0)))
            .insert("tag", new JStr((variant == 1 && i % 6 == 0) ? "new" : "old"));
        AvlMap<String, JVal> base = AvlMap.<String, JVal>empty()
            .insert("id", new JInt(i))
            .insert("score", new JInt(Math.floorMod(i * 13 + variant * (i % 5 == 0 ? 7 : 0), 500)))
            .insert("flag", new JBool(Math.floorMod(i + variant * (i % 9 == 0 ? 1 : 0), 2) == 0))
            .insert("meta", new JObj(meta));
        if (variant == 0 && i % 11 == 0) {
            return base.insert("legacy", J_NULL);
        }
        if (variant == 1 && i % 13 == 0) {
            return base.insert("extra", new JInt(i + 1));
        }
        return base;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<AvlMap<String, JVal>> lefts = IntStream.range(0, n)
            .mapToObj(i -> mkNode(0, i))
            .toList();
        final List<AvlMap<String, JVal>> rights = IntStream.range(0, n)
            .mapToObj(i -> mkNode(1, i))
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), n);
            long total = 0L;
            for (int i = 0; i < k; i++) {
                List<Patch> ps = diffObj(lefts.get(i), rights.get(i));
                for (Patch p : ps) {
                    total = (total * 7L + scorePatch(p)) % 1_000_003L;
                }
            }
            return (int) total;
        };
    }
}
