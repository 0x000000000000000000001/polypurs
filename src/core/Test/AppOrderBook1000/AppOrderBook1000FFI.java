package ffi.Test.AppOrderBook1000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (persistent AVL price books); fixtures are prepared once in makeAction.
public final class AppOrderBook1000FFIFfi {
    private AppOrderBook1000FFIFfi() {}

    private record Entry<K, V>(K key, V val) {}

    private record Node<K, V>(K key, V val, int height, Node<K, V> left, Node<K, V> right) {}

    private record PopMinResult<K, V>(K key, V val, Node<K, V> rest) {}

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

        private static <K, V> PopMinResult<K, V> popMin(Node<K, V> node) {
            if (node.left() == null) {
                return new PopMinResult<>(node.key(), node.val(), node.right());
            }
            PopMinResult<K, V> r = popMin(node.left());
            return new PopMinResult<>(r.key(), r.val(), balance(node.key(), node.val(), r.rest(), node.right()));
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
            PopMinResult<K, V> succ = popMin(node.right());
            return balance(succ.key(), succ.val(), node.left(), succ.rest());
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

        Entry<K, V> findMin() {
            if (root == null) {
                return null;
            }
            Node<K, V> cur = root;
            while (cur.left() != null) {
                cur = cur.left();
            }
            return new Entry<>(cur.key(), cur.val());
        }

        Entry<K, V> findMax() {
            if (root == null) {
                return null;
            }
            Node<K, V> cur = root;
            while (cur.right() != null) {
                cur = cur.right();
            }
            return new Entry<>(cur.key(), cur.val());
        }

        AvlMap<K, V> insert(K key, V val) {
            return new AvlMap<>(insertNode(root, key, val));
        }

        AvlMap<K, V> delete(K key) {
            return new AvlMap<>(deleteNode(root, key));
        }

        <B> B foldValues(B init, BiFunction<B, V, B> f) {
            return foldNode(root, init, f);
        }
    }

    private enum Side { BUY, SELL }

    private record Order(int id, Side side, int price, int qty) {}

    private record Book(
        AvlMap<Integer, List<Order>> bids,
        AvlMap<Integer, List<Order>> asks,
        long volume,
        long turnover
    ) {}

    private record MatchResult(int rem, List<Order> kept, long filled) {}

    private static AvlMap<Integer, List<Order>> addLevel(int price, Order ord, AvlMap<Integer, List<Order>> m) {
        List<Order> prev = m.lookup(price);
        if (prev == null) {
            return m.insert(price, List.of(ord));
        }
        List<Order> next = new ArrayList<>(prev.size() + 1);
        next.addAll(prev);
        next.add(ord);
        return m.insert(price, List.copyOf(next));
    }

    private static MatchResult matchLevel(int qty0, List<Order> queue) {
        int rem = qty0;
        List<Order> kept = new ArrayList<>();
        long filled = 0L;
        for (Order o : queue) {
            if (rem <= 0) {
                kept.add(o);
            } else if (o.qty() <= rem) {
                rem -= o.qty();
                filled += o.qty();
            } else {
                kept.add(new Order(o.id(), o.side(), o.price(), o.qty() - rem));
                filled += rem;
                rem = 0;
            }
        }
        return new MatchResult(rem, List.copyOf(kept), filled);
    }

    private static Book matchBuy(Order ord, Book bk) {
        if (ord.qty() <= 0) {
            return bk;
        }
        Entry<Integer, List<Order>> bestAsk = bk.asks().findMin();
        if (bestAsk != null && bestAsk.key().intValue() <= ord.price()) {
            int askPrice = bestAsk.key().intValue();
            MatchResult mr = matchLevel(ord.qty(), bestAsk.val());
            AvlMap<Integer, List<Order>> asks = mr.kept().isEmpty()
                ? bk.asks().delete(askPrice)
                : bk.asks().insert(askPrice, mr.kept());
            Book bk1 = new Book(
                bk.bids(),
                asks,
                Math.floorMod(bk.volume() + mr.filled(), 1_000_003L),
                Math.floorMod(bk.turnover() + mr.filled() * (long) askPrice, 1_000_003L)
            );
            return matchBuy(new Order(ord.id(), ord.side(), ord.price(), mr.rem()), bk1);
        }
        return new Book(addLevel(ord.price(), ord, bk.bids()), bk.asks(), bk.volume(), bk.turnover());
    }

    private static Book matchSell(Order ord, Book bk) {
        if (ord.qty() <= 0) {
            return bk;
        }
        Entry<Integer, List<Order>> bestBid = bk.bids().findMax();
        if (bestBid != null && bestBid.key().intValue() >= ord.price()) {
            int bidPrice = bestBid.key().intValue();
            MatchResult mr = matchLevel(ord.qty(), bestBid.val());
            AvlMap<Integer, List<Order>> bids = mr.kept().isEmpty()
                ? bk.bids().delete(bidPrice)
                : bk.bids().insert(bidPrice, mr.kept());
            Book bk1 = new Book(
                bids,
                bk.asks(),
                Math.floorMod(bk.volume() + mr.filled(), 1_000_003L),
                Math.floorMod(bk.turnover() + mr.filled() * (long) bidPrice, 1_000_003L)
            );
            return matchSell(new Order(ord.id(), ord.side(), ord.price(), mr.rem()), bk1);
        }
        return new Book(bk.bids(), addLevel(ord.price(), ord, bk.asks()), bk.volume(), bk.turnover());
    }

    private static Book processOrder(Book bk, Order ord) {
        return ord.side() == Side.BUY ? matchBuy(ord, bk) : matchSell(ord, bk);
    }

    private static List<Order> buildOrders(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> new Order(
                i,
                i % 2 == 0 ? Side.BUY : Side.SELL,
                95 + Math.floorMod(i * 17 + 3, 20),
                1 + Math.floorMod(i * 7 + 2, 15)
            ))
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Order> orders = buildOrders(n);
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), orders.size());
            Book bk = new Book(AvlMap.empty(), AvlMap.empty(), 0L, 0L);
            for (int i = 0; i < k; i++) {
                bk = processOrder(bk, orders.get(i));
            }
            long bidCount = bk.bids().foldValues(0L, (acc, xs) -> acc + xs.size());
            long askCount = bk.asks().foldValues(0L, (acc, xs) -> acc + xs.size());
            return (int) Math.floorMod(
                bk.turnover() + bk.volume() * 7L + bidCount * 13L + askCount * 19L,
                1_000_003L
            );
        };
    }
}
