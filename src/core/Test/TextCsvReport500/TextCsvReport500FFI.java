package ffi.Test.TextCsvReport500;

import java.util.ArrayList;
import java.util.List;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

// FP-style native Java implementation (persistent AVL aggregation map); fixtures are prepared once in makeAction.
public final class TextCsvReport500FFIFfi {
    private TextCsvReport500FFIFfi() {}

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

        private static <K, V, B> B foldNode(Node<K, V> node, B init, BiFunction<B, V, B> f) {
            if (node == null) {
                return init;
            }
            B b1 = foldNode(node.left(), init, f);
            B b2 = f.apply(b1, node.val());
            return foldNode(node.right(), b2, f);
        }

        <B> B foldValues(B init, BiFunction<B, V, B> f) {
            return foldNode(root, init, f);
        }
    }

    private record RowStats(long count, long totalCents, long maxCents) {}

    private static List<String> parseCsvFields(String line) {
        return parseCsvGo(line, 0, line.length(), false, new StringBuilder(), new ArrayList<>());
    }

    private static List<String> parseCsvGo(
        String line, int i, int n, boolean inQ, StringBuilder cur, List<String> acc
    ) {
        if (i >= n) {
            acc.add(cur.toString());
            return acc;
        }
        char c = line.charAt(i);
        if (c == '"') {
            if (inQ && i + 1 < n && line.charAt(i + 1) == '"') {
                cur.append('"');
                return parseCsvGo(line, i + 2, n, true, cur, acc);
            }
            return parseCsvGo(line, i + 1, n, !inQ, cur, acc);
        }
        if (c == ',' && !inQ) {
            acc.add(cur.toString());
            return parseCsvGo(line, i + 1, n, false, new StringBuilder(), acc);
        }
        cur.append(c);
        return parseCsvGo(line, i + 1, n, inQ, cur, acc);
    }

    private static long parseIntSimple(String s) {
        long acc = 0L;
        for (int i = 0, len = s.length(); i < len; i++) {
            char c = s.charAt(i);
            if (c >= '0' && c <= '9') {
                acc = acc * 10L + (c - '0');
            } else {
                break;
            }
        }
        return acc;
    }

    private static String mkCsv(int n) {
        String[] cats = {"books", "food", "tech", "home", "music", "games", "tools", "sport"};
        return IntStream.range(0, n)
            .mapToObj(i -> {
                String cat = cats[i % 8];
                int qty = 1 + Math.floorMod(i * 3, 9);
                int price = 100 + Math.floorMod(i * 47 + 19, 900);
                if (i % 5 == 0) {
                    return i + "," + cat + "," + qty + "," + price + ",\"item, " + i + "\"";
                }
                return i + "," + cat + "," + qty + "," + price + ",item_" + i;
            })
            .collect(Collectors.joining("\n"));
    }

    private static int run(String text, int maxLines) {
        if (text.isEmpty() || maxLines <= 0) {
            return 0;
        }
        String[] lines = text.split("\n", -1);
        int limit = Math.min(maxLines, lines.length);
        AvlMap<String, RowStats> agg = AvlMap.empty();
        for (int i = 0; i < limit; i++) {
            List<String> cols = parseCsvFields(lines[i]);
            String cat = cols.size() > 1 ? cols.get(1) : "";
            long qty = cols.size() > 2 ? parseIntSimple(cols.get(2)) : 0L;
            long price = cols.size() > 3 ? parseIntSimple(cols.get(3)) : 0L;
            long amt = qty * price;
            if (!cat.isEmpty()) {
                RowStats prev = agg.lookup(cat);
                if (prev == null) {
                    agg = agg.insert(cat, new RowStats(1L, amt, amt));
                } else {
                    agg = agg.insert(cat, new RowStats(
                        prev.count() + 1L,
                        prev.totalCents() + amt,
                        Math.max(prev.maxCents(), amt)
                    ));
                }
            }
        }
        long res = agg.foldValues(0L, (acc, st) ->
            (acc * 31L + st.count() * 7L + st.totalCents() + st.maxCents()) % 1_000_003L
        );
        return (int) res;
    }

    public static Function<Object, Object> makeAction(int size) {
        final String csv = mkCsv(Math.max(0, size));
        return arg -> {
            int count = ((Integer) arg).intValue();
            return run(csv, Math.max(0, count));
        };
    }
}
