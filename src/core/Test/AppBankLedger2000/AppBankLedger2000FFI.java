package ffi.Test.AppBankLedger2000;

import java.util.List;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (persistent AVL ledger and ADT transactions); fixtures are prepared once in makeAction.
public final class AppBankLedger2000FFIFfi {
    private AppBankLedger2000FFIFfi() {}

    private record Node<K, V>(K key, V val, int height, Node<K, V> left, Node<K, V> right) {}

    private record AvlMap<K extends Comparable<K>, V>(Node<K, V> root) {
        static <K extends Comparable<K>, V> AvlMap<K, V> empty() {
            return new AvlMap<>(null);
        }

        private static <K, V> int height(Node<K, V> n) {
            return n == null ? 0 : n.height();
        }

        private static <K, V> Node<K, V> mk(K key, V val, Node<K, V> left, Node<K, V> right) {
            return new Node<>(key, val, 1 + Math.max(height(left), height(right)), left, right);
        }

        private static <K, V> Node<K, V> rotRight(Node<K, V> y) {
            Node<K, V> x = y.left();
            return mk(x.key(), x.val(), x.left(), mk(y.key(), y.val(), x.right(), y.right()));
        }

        private static <K, V> Node<K, V> rotLeft(Node<K, V> x) {
            Node<K, V> y = x.right();
            return mk(y.key(), y.val(), mk(x.key(), x.val(), x.left(), y.left()), y.right());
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

        private static <K, V, B> B foldNode(Node<K, V> node, B init, BiFunction<B, V, B> f) {
            if (node == null) {
                return init;
            }
            B b1 = foldNode(node.left(), init, f);
            B b2 = f.apply(b1, node.val());
            return foldNode(node.right(), b2, f);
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

        AvlMap<K, V> insert(K key, V val) {
            return new AvlMap<>(insertNode(root, key, val));
        }

        <B> B foldValues(B init, BiFunction<B, V, B> f) {
            return foldNode(root, init, f);
        }
    }

    private sealed interface Tx permits Deposit, Withdraw, Transfer {}

    private record Deposit(String acc, int amt) implements Tx {}
    private record Withdraw(String acc, int amt) implements Tx {}
    private record Transfer(String src, String dst, int amt) implements Tx {}

    private record Ledger(AvlMap<String, Integer> balances, long rejected, long fees) {}

    private static Ledger applyTx(Ledger st, Tx tx) {
        if (tx instanceof Deposit d) {
            Integer curObj = st.balances().lookup(d.acc());
            int cur = curObj == null ? 0 : curObj.intValue();
            return new Ledger(st.balances().insert(d.acc(), cur + d.amt()), st.rejected(), st.fees());
        }
        if (tx instanceof Withdraw w) {
            Integer curObj = st.balances().lookup(w.acc());
            int cur = curObj == null ? 0 : curObj.intValue();
            if (cur < w.amt()) {
                return new Ledger(st.balances(), st.rejected() + 1L, st.fees());
            }
            return new Ledger(st.balances().insert(w.acc(), cur - w.amt()), st.rejected(), st.fees());
        }
        Transfer t = (Transfer) tx;
        int fee = Math.max(t.amt() / 50, 1);
        Integer curSrcObj = st.balances().lookup(t.src());
        int curSrc = curSrcObj == null ? 0 : curSrcObj.intValue();
        if (t.src().equals(t.dst()) || curSrc < t.amt() + fee) {
            return new Ledger(st.balances(), st.rejected() + 1L, st.fees());
        }
        Integer curDstObj = st.balances().lookup(t.dst());
        int curDst = curDstObj == null ? 0 : curDstObj.intValue();
        AvlMap<String, Integer> b1 = st.balances().insert(t.src(), curSrc - t.amt() - fee);
        AvlMap<String, Integer> b2 = b1.insert(t.dst(), curDst + t.amt());
        return new Ledger(b2, st.rejected(), Math.floorMod(st.fees() + fee, 1_000_003L));
    }

    private static List<Tx> buildTxs(int n) {
        List<String> accts = IntStream.range(0, 64).mapToObj(i -> "acct_" + i).toList();
        return IntStream.range(0, n)
            .mapToObj(i -> {
                if (i < 64) {
                    return (Tx) new Deposit(accts.get(i), 500 + Math.floorMod(i * 37, 500));
                }
                return switch (Math.floorMod(i, 5)) {
                    case 0 -> new Deposit(
                        accts.get(Math.floorMod(i * 7, 64)),
                        50 + Math.floorMod(i * 13, 200)
                    );
                    case 1 -> new Withdraw(
                        accts.get(Math.floorMod(i * 11, 64)),
                        30 + Math.floorMod(i * 17, 300)
                    );
                    default -> new Transfer(
                        accts.get(Math.floorMod(i * 13 + 3, 64)),
                        accts.get(Math.floorMod(i * 29 + 7, 64)),
                        20 + Math.floorMod(i * 19, 180)
                    );
                };
            })
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Tx> txs = buildTxs(n);
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), txs.size());
            Ledger st = new Ledger(AvlMap.empty(), 0L, 0L);
            for (int i = 0; i < k; i++) {
                st = applyTx(st, txs.get(i));
            }
            long balSum = st.balances().foldValues(0L, (acc, b) ->
                Math.floorMod(acc * 3L + b.intValue(), 1_000_003L)
            );
            return (int) Math.floorMod(balSum + st.fees() * 7L + st.rejected() * 19L, 1_000_003L);
        };
    }
}
