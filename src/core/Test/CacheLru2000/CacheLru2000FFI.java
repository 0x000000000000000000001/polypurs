package ffi.Test.CacheLru2000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class CacheLru2000FFIFfi {
    private static final long MOD = 1_000_003L;

    private CacheLru2000FFIFfi() {}

    private record Node<K, V>(K key, V val, int height, int size, Node<K, V> left, Node<K, V> right) {}

    private record PopMin<K, V>(K key, V val, Node<K, V> rest) {}

    private record KeyVal<K, V>(K key, V val) {}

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
                Node<K, V> nl = rotLeft(left);
                return rotRight(mk(key, val, nl, right));
            }
            return rotRight(mk(key, val, left, right));
        }
        if (bf < -1) {
            if (height(right.right()) < height(right.left())) {
                Node<K, V> nr = rotRight(right);
                return rotLeft(mk(key, val, left, nr));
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

    private static <K, V> PopMin<K, V> popMin(Node<K, V> node) {
        if (node.left() == null) {
            return new PopMin<>(node.key(), node.val(), node.right());
        }
        PopMin<K, V> pm = popMin(node.left());
        return new PopMin<>(pm.key(), pm.val(), balance(node.key(), node.val(), pm.rest(), node.right()));
    }

    private static <K extends Comparable<K>, V> Node<K, V> deleteNode(Node<K, V> node, K key) {
        if (node == null) {
            return null;
        }
        int cmp = key.compareTo(node.key());
        if (cmp < 0) {
            return balance(node.key(), node.val(), deleteNode(node.left(), key), node.right());
        }
        if (cmp > 0) {
            return balance(node.key(), node.val(), node.left(), deleteNode(node.right(), key));
        }
        if (node.left() == null) {
            return node.right();
        }
        if (node.right() == null) {
            return node.left();
        }
        PopMin<K, V> pm = popMin(node.right());
        return balance(pm.key(), pm.val(), node.left(), pm.rest());
    }

    private record AvlMap<K extends Comparable<K>, V>(Node<K, V> root) {
        static <K extends Comparable<K>, V> AvlMap<K, V> empty() {
            return new AvlMap<>(null);
        }

        int len() {
            return size(root);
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

        KeyVal<K, V> findMin() {
            Node<K, V> cur = root;
            if (cur == null) {
                return null;
            }
            while (cur.left() != null) {
                cur = cur.left();
            }
            return new KeyVal<>(cur.key(), cur.val());
        }

        AvlMap<K, V> insert(K key, V val) {
            return new AvlMap<>(insertNode(root, key, val));
        }

        AvlMap<K, V> delete(K key) {
            return new AvlMap<>(deleteNode(root, key));
        }
    }

    private sealed interface Op permits Get, Put {}

    private record Get(int key) implements Op {}

    private record Put(int key, int val) implements Op {}

    private record ValTick(int val, int tick) {}

    private record LruState(
        int cap,
        int tick,
        AvlMap<Integer, ValTick> byKey,
        AvlMap<Integer, Integer> byTick,
        long acc
    ) {}

    private static LruState lruGet(int k, LruState st) {
        ValTick found = st.byKey().lookup(k);
        if (found == null) {
            return new LruState(
                st.cap(),
                st.tick(),
                st.byKey(),
                st.byTick(),
                Math.floorMod(st.acc() * 3L + 1L, MOD)
            );
        }
        int t = st.tick() + 1;
        AvlMap<Integer, Integer> byTick = st.byTick().delete(found.tick()).insert(t, k);
        AvlMap<Integer, ValTick> byKey = st.byKey().insert(k, new ValTick(found.val(), t));
        return new LruState(
            st.cap(),
            t,
            byKey,
            byTick,
            Math.floorMod(st.acc() * 3L + found.val(), MOD)
        );
    }

    private static LruState lruPut(int k, int val, LruState st) {
        int t = st.tick() + 1;
        ValTick found = st.byKey().lookup(k);
        if (found != null) {
            AvlMap<Integer, Integer> byTick = st.byTick().delete(found.tick()).insert(t, k);
            AvlMap<Integer, ValTick> byKey = st.byKey().insert(k, new ValTick(val, t));
            return new LruState(st.cap(), t, byKey, byTick, st.acc());
        }
        AvlMap<Integer, ValTick> byKey1 = st.byKey();
        AvlMap<Integer, Integer> byTick1 = st.byTick();
        if (byKey1.len() >= st.cap()) {
            KeyVal<Integer, Integer> oldest = byTick1.findMin();
            if (oldest != null) {
                byKey1 = byKey1.delete(oldest.val());
                byTick1 = byTick1.delete(oldest.key());
            }
        }
        return new LruState(
            st.cap(),
            t,
            byKey1.insert(k, new ValTick(val, t)),
            byTick1.insert(t, k),
            st.acc()
        );
    }

    private static LruState stepOp(LruState st, Op op) {
        if (op instanceof Get g) {
            return lruGet(g.key(), st);
        }
        Put p = (Put) op;
        return lruPut(p.key(), p.val(), st);
    }

    private static List<Op> buildOps(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                int k = Math.floorMod(i * 37 + 13, 192);
                if (i % 3 == 0) {
                    return (Op) new Put(k, Math.floorMod(i * 11 + 5, 997));
                }
                return (Op) new Get(k);
            })
            .toList();
    }

    private static int run(List<Op> ops, int count) {
        int k = Math.min(Math.max(0, count), ops.size());
        LruState st = new LruState(128, 0, AvlMap.empty(), AvlMap.empty(), 0L);
        for (int i = 0; i < k; i++) {
            st = stepOp(st, ops.get(i));
        }
        return (int) st.acc();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Op> ops = buildOps(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(ops, count);
        };
    }
}
