package ffi.Test.AppSalesJoin1000;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (persistent AVL join and grouping); fixtures are prepared once in makeAction.
public final class AppSalesJoin1000FFIFfi {
    private AppSalesJoin1000FFIFfi() {}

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

        private static <K, V> void collectValues(Node<K, V> node, List<V> out) {
            if (node == null) {
                return;
            }
            collectValues(node.left(), out);
            out.add(node.val());
            collectValues(node.right(), out);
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

        List<V> values() {
            List<V> out = new ArrayList<>();
            collectValues(root, out);
            return out;
        }
    }

    private record Product(int prodId, int cat, int unitPrice, int cost) {}
    private record Sale(int prodId, int region, int qty) {}
    private record GroupAgg(long revenue, long profit, long units) {}

    private record RegionCat(int region, int cat) implements Comparable<RegionCat> {
        @Override
        public int compareTo(RegionCat other) {
            int c = Integer.compare(this.region, other.region);
            return c != 0 ? c : Integer.compare(this.cat, other.cat);
        }
    }

    private static List<Product> buildProducts(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                int cost = 20 + Math.floorMod(i * 19 + 5, 180);
                return new Product(
                    i,
                    Math.floorMod(i, 10),
                    cost + 10 + Math.floorMod(i * 13, 90),
                    cost
                );
            })
            .toList();
    }

    private static List<Sale> buildSales(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> new Sale(
                Math.floorMod(i * 37 + 11, 120),
                Math.floorMod(i * 7 + 3, 8),
                1 + Math.floorMod(i * 5, 12)
            ))
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Product> prods = buildProducts(100);
        final List<Sale> sales = buildSales(Math.max(0, size));
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), sales.size());

            AvlMap<Integer, Product> prodMap = AvlMap.empty();
            for (Product p : prods) {
                prodMap = prodMap.insert(p.prodId(), p);
            }

            AvlMap<RegionCat, GroupAgg> grouped = AvlMap.empty();
            for (int i = 0; i < k; i++) {
                Sale s = sales.get(i);
                Product p = prodMap.lookup(s.prodId());
                if (p == null) {
                    continue;
                }
                RegionCat key = new RegionCat(s.region(), p.cat());
                long rev = (long) s.qty() * (long) p.unitPrice();
                long prof = (long) s.qty() * (long) (p.unitPrice() - p.cost());
                long units = s.qty();
                GroupAgg prev = grouped.lookup(key);
                if (prev == null) {
                    grouped = grouped.insert(key, new GroupAgg(rev, prof, units));
                } else {
                    grouped = grouped.insert(key, new GroupAgg(
                        prev.revenue() + rev,
                        prev.profit() + prof,
                        prev.units() + units
                    ));
                }
            }

            List<GroupAgg> sorted = grouped.values();
            sorted.sort(Comparator.comparingLong(GroupAgg::profit).reversed());
            long acc = 0L;
            for (GroupAgg g : sorted) {
                acc = Math.floorMod(acc * 31L + g.revenue() + g.profit() * 3L + g.units(), 1_000_003L);
            }
            return (int) acc;
        };
    }
}
