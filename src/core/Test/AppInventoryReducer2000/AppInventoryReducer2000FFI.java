package ffi.Test.AppInventoryReducer2000;

import java.util.List;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.function.UnaryOperator;
import java.util.stream.IntStream;

// FP-style native Java implementation (persistent AVL state map and ADT actions); fixtures are prepared once in makeAction.
public final class AppInventoryReducer2000FFIFfi {
    private AppInventoryReducer2000FFIFfi() {}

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
            return new Node<>(key, val, 1 + Math.max(height(left), height(right)), 1 + size(left) + size(right), left, right);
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

        private static <K, V> Node<K, V> mapNode(Node<K, V> node, UnaryOperator<V> f) {
            if (node == null) {
                return null;
            }
            return new Node<>(
                node.key(),
                f.apply(node.val()),
                node.height(),
                node.size(),
                mapNode(node.left(), f),
                mapNode(node.right(), f)
            );
        }

        private static <K, V, B> B foldNode(Node<K, V> node, B init, BiFunction<B, V, B> f) {
            if (node == null) {
                return init;
            }
            B b1 = foldNode(node.left(), init, f);
            B b2 = f.apply(b1, node.val());
            return foldNode(node.right(), b2, f);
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

        AvlMap<K, V> insert(K key, V val) {
            return new AvlMap<>(insertNode(root, key, val));
        }

        AvlMap<K, V> mapValues(UnaryOperator<V> f) {
            return new AvlMap<>(mapNode(root, f));
        }

        <B> B foldValues(B init, BiFunction<B, V, B> f) {
            return foldNode(root, init, f);
        }
    }

    private record ItemRec(int sku, String name, int qty, int reserved, int priceCents, int bin, int category) {}

    private sealed interface Action permits
        AddItem, Restock, Sell, Reserve, Release, Reprice, MoveBin, Rename, DiscountCat, Audit {}

    private record AddItem(int sku, String name, int priceCents, int category, int bin) implements Action {}
    private record Restock(int sku, int delta) implements Action {}
    private record Sell(int sku, int delta) implements Action {}
    private record Reserve(int sku, int delta) implements Action {}
    private record Release(int sku, int delta) implements Action {}
    private record Reprice(int sku, int newPrice) implements Action {}
    private record MoveBin(int sku, int newBin) implements Action {}
    private record Rename(int sku, String newName) implements Action {}
    private record DiscountCat(int category, int pct) implements Action {}
    private record Audit(int tag) implements Action {}

    private record InvState(AvlMap<Integer, ItemRec> items, long revenue, long audits) {}

    private static InvState reduce(InvState st, Action act) {
        if (act instanceof AddItem a) {
            ItemRec item = new ItemRec(a.sku(), a.name(), 10, 0, a.priceCents(), a.bin(), a.category());
            return new InvState(st.items().insert(a.sku(), item), st.revenue(), st.audits());
        }
        if (act instanceof Restock a) {
            ItemRec it = st.items().lookup(a.sku());
            if (it == null) {
                return st;
            }
            ItemRec next = new ItemRec(it.sku(), it.name(), it.qty() + a.delta(), it.reserved(), it.priceCents(), it.bin(), it.category());
            return new InvState(st.items().insert(a.sku(), next), st.revenue(), st.audits());
        }
        if (act instanceof Sell a) {
            ItemRec it = st.items().lookup(a.sku());
            if (it == null) {
                return st;
            }
            int avail = it.qty() - it.reserved();
            int sold = Math.min(avail, a.delta());
            if (sold <= 0) {
                return st;
            }
            ItemRec next = new ItemRec(it.sku(), it.name(), it.qty() - sold, it.reserved(), it.priceCents(), it.bin(), it.category());
            long rev = Math.floorMod(st.revenue() + (long) sold * (long) it.priceCents(), 1_000_003L);
            return new InvState(st.items().insert(a.sku(), next), rev, st.audits());
        }
        if (act instanceof Reserve a) {
            ItemRec it = st.items().lookup(a.sku());
            if (it == null) {
                return st;
            }
            int takeAmt = Math.min(it.qty() - it.reserved(), a.delta());
            ItemRec next = new ItemRec(it.sku(), it.name(), it.qty(), it.reserved() + takeAmt, it.priceCents(), it.bin(), it.category());
            return new InvState(st.items().insert(a.sku(), next), st.revenue(), st.audits());
        }
        if (act instanceof Release a) {
            ItemRec it = st.items().lookup(a.sku());
            if (it == null) {
                return st;
            }
            int rel = Math.min(it.reserved(), a.delta());
            ItemRec next = new ItemRec(it.sku(), it.name(), it.qty(), it.reserved() - rel, it.priceCents(), it.bin(), it.category());
            return new InvState(st.items().insert(a.sku(), next), st.revenue(), st.audits());
        }
        if (act instanceof Reprice a) {
            ItemRec it = st.items().lookup(a.sku());
            if (it == null) {
                return st;
            }
            ItemRec next = new ItemRec(it.sku(), it.name(), it.qty(), it.reserved(), a.newPrice(), it.bin(), it.category());
            return new InvState(st.items().insert(a.sku(), next), st.revenue(), st.audits());
        }
        if (act instanceof MoveBin a) {
            ItemRec it = st.items().lookup(a.sku());
            if (it == null) {
                return st;
            }
            ItemRec next = new ItemRec(it.sku(), it.name(), it.qty(), it.reserved(), it.priceCents(), a.newBin(), it.category());
            return new InvState(st.items().insert(a.sku(), next), st.revenue(), st.audits());
        }
        if (act instanceof Rename a) {
            ItemRec it = st.items().lookup(a.sku());
            if (it == null) {
                return st;
            }
            ItemRec next = new ItemRec(it.sku(), a.newName(), it.qty(), it.reserved(), it.priceCents(), it.bin(), it.category());
            return new InvState(st.items().insert(a.sku(), next), st.revenue(), st.audits());
        }
        if (act instanceof DiscountCat a) {
            int cat = a.category();
            int pct = a.pct();
            AvlMap<Integer, ItemRec> updated = st.items().mapValues(it -> {
                if (it.category() == cat) {
                    int np = (it.priceCents() * (100 - pct)) / 100;
                    return new ItemRec(it.sku(), it.name(), it.qty(), it.reserved(), Math.max(np, 10), it.bin(), it.category());
                }
                return it;
            });
            return new InvState(updated, st.revenue(), st.audits());
        }
        Audit a = (Audit) act;
        long nextAudits = Math.floorMod(st.audits() + a.tag() + st.items().len(), 1_000_003L);
        return new InvState(st.items(), st.revenue(), nextAudits);
    }

    private static List<Action> buildActions(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                if (i < 64) {
                    return (Action) new AddItem(
                        i,
                        "sku_" + i,
                        100 + Math.floorMod(i * 37, 900),
                        Math.floorMod(i, 6),
                        Math.floorMod(i, 16)
                    );
                }
                int sku = Math.floorMod(i * 23 + 7, 64);
                return switch (Math.floorMod(i, 10)) {
                    case 0 -> new Restock(sku, 1 + Math.floorMod(i, 12));
                    case 1 -> new Sell(sku, 1 + Math.floorMod(i, 7));
                    case 2 -> new Reserve(sku, 1 + Math.floorMod(i, 5));
                    case 3 -> new Release(sku, 1 + Math.floorMod(i, 4));
                    case 4 -> new Reprice(sku, 120 + Math.floorMod(i * 19, 800));
                    case 5 -> new MoveBin(sku, Math.floorMod(i * 5, 16));
                    case 6 -> new Rename(sku, "rn_" + Math.floorMod(i, 31));
                    case 7 -> new Sell(sku, 2);
                    case 8 -> Math.floorMod(i, 40) == 8
                        ? new DiscountCat(Math.floorMod(i, 6), 5)
                        : new Restock(sku, 3);
                    default -> new Audit(Math.floorMod(i, 97));
                };
            })
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Action> acts = buildActions(n);
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), acts.size());
            InvState st = new InvState(AvlMap.empty(), 0L, 0L);
            for (int i = 0; i < k; i++) {
                st = reduce(st, acts.get(i));
            }
            long stockHash = st.items().foldValues(0L, (acc, it) ->
                Math.floorMod(
                    acc * 7L + (long) it.qty() * 3L + it.reserved() + it.priceCents() + it.bin(),
                    1_000_003L
                )
            );
            return (int) Math.floorMod(st.revenue() + st.audits() * 13L + stockHash, 1_000_003L);
        };
    }
}
