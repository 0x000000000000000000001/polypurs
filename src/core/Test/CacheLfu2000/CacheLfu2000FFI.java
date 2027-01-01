package ffi.Test.CacheLfu2000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class CacheLfu2000FFIFfi {
    private static final long MOD = 1_000_003L;

    private CacheLfu2000FFIFfi() {}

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

    private record RankKey(int freq, int tick) implements Comparable<RankKey> {
        @Override
        public int compareTo(RankKey o) {
            int c = Integer.compare(this.freq, o.freq);
            return c != 0 ? c : Integer.compare(this.tick, o.tick);
        }
    }

    private record Entry(int val, int freq, int tick) {}

    private sealed interface Op permits Get, Put {}

    private record Get(int key) implements Op {}

    private record Put(int key, int val) implements Op {}

    private record LfuState(
        int cap,
        int tick,
        AvlMap<Integer, Entry> byKey,
        AvlMap<RankKey, Integer> byRank,
        long acc
    ) {}

    private static LfuState lfuGet(int k, LfuState st) {
        Entry e = st.byKey().lookup(k);
        if (e == null) {
            return new LfuState(
                st.cap(),
                st.tick(),
                st.byKey(),
                st.byRank(),
                Math.floorMod(st.acc() * 5L + 1L, MOD)
            );
        }
        int t = st.tick() + 1;
        int f = e.freq() + 1;
        AvlMap<RankKey, Integer> byRank = st.byRank()
            .delete(new RankKey(e.freq(), e.tick()))
            .insert(new RankKey(f, t), k);
        AvlMap<Integer, Entry> byKey = st.byKey().insert(k, new Entry(e.val(), f, t));
        return new LfuState(
            st.cap(),
            t,
            byKey,
            byRank,
            Math.floorMod(st.acc() * 5L + e.val(), MOD)
        );
    }

    private static LfuState lfuPut(int k, int val, LfuState st) {
        int t = st.tick() + 1;
        Entry e = st.byKey().lookup(k);
        if (e != null) {
            int f = e.freq() + 1;
            AvlMap<RankKey, Integer> byRank = st.byRank()
                .delete(new RankKey(e.freq(), e.tick()))
                .insert(new RankKey(f, t), k);
            AvlMap<Integer, Entry> byKey = st.byKey().insert(k, new Entry(val, f, t));
            return new LfuState(st.cap(), t, byKey, byRank, st.acc());
        }
        AvlMap<Integer, Entry> byKey1 = st.byKey();
        AvlMap<RankKey, Integer> byRank1 = st.byRank();
        if (byKey1.len() >= st.cap()) {
            KeyVal<RankKey, Integer> victim = byRank1.findMin();
            if (victim != null) {
                byKey1 = byKey1.delete(victim.val());
                byRank1 = byRank1.delete(victim.key());
            }
        }
        return new LfuState(
            st.cap(),
            t,
            byKey1.insert(k, new Entry(val, 1, t)),
            byRank1.insert(new RankKey(1, t), k),
            st.acc()
        );
    }

    private static LfuState stepOp(LfuState st, Op op) {
        if (op instanceof Get g) {
            return lfuGet(g.key(), st);
        }
        Put p = (Put) op;
        return lfuPut(p.key(), p.val(), st);
    }

    private static List<Op> buildOps(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                int k = Math.floorMod(i * 29 + 7, 180);
                if (i % 3 == 0) {
                    return (Op) new Put(k, Math.floorMod(i * 13 + 3, 997));
                }
                return (Op) new Get(k);
            })
            .toList();
    }

    private static int run(List<Op> ops, int count) {
        int k = Math.min(Math.max(0, count), ops.size());
        LfuState st = new LfuState(128, 0, AvlMap.empty(), AvlMap.empty(), 0L);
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
