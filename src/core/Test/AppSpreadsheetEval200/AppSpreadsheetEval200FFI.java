package ffi.Test.AppSpreadsheetEval200;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (ADT formulas and persistent AVL memo); fixtures are prepared once in makeAction.
public final class AppSpreadsheetEval200FFIFfi {
    private AppSpreadsheetEval200FFIFfi() {}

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
    }

    private sealed interface Formula permits FConst, FRef, FAdd, FMul, FSumRange, FIfPos {}

    private record FConst(long value) implements Formula {}
    private record FRef(int idx) implements Formula {}
    private record FAdd(Formula left, Formula right) implements Formula {}
    private record FMul(Formula left, Formula right) implements Formula {}
    private record FSumRange(int lo, int hi) implements Formula {}
    private record FIfPos(Formula cond, Formula thenBr, Formula elseBr) implements Formula {}

    private record EvalResult(long value, AvlMap<Integer, Long> memo) {}

    private static EvalResult evalCell(int idx, List<Formula> sheet, AvlMap<Integer, Long> memo) {
        Long cached = memo.lookup(idx);
        if (cached != null) {
            return new EvalResult(cached.longValue(), memo);
        }
        if (idx < 0 || idx >= sheet.size()) {
            return new EvalResult(0L, memo);
        }
        EvalResult r = evalFormula(sheet.get(idx), sheet, memo);
        return new EvalResult(r.value(), r.memo().insert(idx, r.value()));
    }

    private static EvalResult evalFormula(Formula f, List<Formula> sheet, AvlMap<Integer, Long> memo) {
        if (f instanceof FConst c) {
            return new EvalResult(c.value(), memo);
        }
        if (f instanceof FRef r) {
            return evalCell(r.idx(), sheet, memo);
        }
        if (f instanceof FAdd a) {
            EvalResult ra = evalFormula(a.left(), sheet, memo);
            EvalResult rb = evalFormula(a.right(), sheet, ra.memo());
            return new EvalResult(Math.floorMod(ra.value() + rb.value(), 1_000_003L), rb.memo());
        }
        if (f instanceof FMul m) {
            EvalResult ra = evalFormula(m.left(), sheet, memo);
            EvalResult rb = evalFormula(m.right(), sheet, ra.memo());
            return new EvalResult(Math.floorMod(ra.value() * rb.value(), 1_000_003L), rb.memo());
        }
        if (f instanceof FSumRange sr) {
            long acc = 0L;
            AvlMap<Integer, Long> curMemo = memo;
            for (int i = sr.lo(); i <= sr.hi(); i++) {
                EvalResult r = evalCell(i, sheet, curMemo);
                acc = Math.floorMod(acc + r.value(), 1_000_003L);
                curMemo = r.memo();
            }
            return new EvalResult(acc, curMemo);
        }
        FIfPos ip = (FIfPos) f;
        EvalResult rc = evalFormula(ip.cond(), sheet, memo);
        if (Math.floorMod(rc.value(), 2L) == 0L) {
            return evalFormula(ip.thenBr(), sheet, rc.memo());
        }
        return evalFormula(ip.elseBr(), sheet, rc.memo());
    }

    private static List<Formula> buildSheet(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                if (i < 20) {
                    return (Formula) new FConst(3L + Math.floorMod((long) i * 11L + 5L, 47L));
                }
                return switch (i % 5) {
                    case 0 -> new FAdd(
                        new FRef(i - 1),
                        new FMul(new FRef(i - 7), new FConst(3L))
                    );
                    case 1 -> new FSumRange(Math.max(0, i - 8), i - 1);
                    case 2 -> new FIfPos(
                        new FRef(i - 3),
                        new FAdd(new FRef(i - 2), new FConst(11L)),
                        new FMul(new FRef(i - 5), new FConst(2L))
                    );
                    case 3 -> new FMul(
                        new FRef((i * 3) % i),
                        new FAdd(new FRef(i - 1), new FConst(1L))
                    );
                    default -> new FAdd(
                        new FSumRange(Math.max(0, i - 5), i - 1),
                        new FRef(i - 9)
                    );
                };
            })
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Formula> sheet = buildSheet(n);
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), sheet.size());
            List<Formula> slice = (k == sheet.size()) ? sheet : sheet.subList(0, k);
            long acc = 0L;
            AvlMap<Integer, Long> memo = AvlMap.empty();
            for (int i = 0; i < k; i++) {
                EvalResult r = evalCell(i, slice, memo);
                acc = Math.floorMod(acc * 7L + r.value(), 1_000_003L);
                memo = r.memo();
            }
            return (int) acc;
        };
    }
}
