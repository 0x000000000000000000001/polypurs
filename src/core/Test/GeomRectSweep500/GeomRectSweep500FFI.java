package ffi.Test.GeomRectSweep500;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;
import java.util.stream.Stream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GeomRectSweep500FFIFfi {
    private static final long MOD = 1_000_003L;

    private GeomRectSweep500FFIFfi() {}

    private record Event(int x, int y1, int y2, int delta) {}

    private sealed interface RBMap permits RBLeaf, RBNode {}

    private record RBLeaf() implements RBMap {}

    private record RBNode(boolean red, RBMap left, int key, int val, RBMap right) implements RBMap {}

    private static final RBMap LEAF = new RBLeaf();

    private static RBMap balance(boolean red, RBMap l, int k, int v, RBMap r) {
        if (!red) {
            if (l instanceof RBNode ln && ln.red()) {
                if (ln.left() instanceof RBNode ll && ll.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, ll.left(), ll.key(), ll.val(), ll.right()),
                        ln.key(),
                        ln.val(),
                        new RBNode(false, ln.right(), k, v, r)
                    );
                }
                if (ln.right() instanceof RBNode lr && lr.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, ln.left(), ln.key(), ln.val(), lr.left()),
                        lr.key(),
                        lr.val(),
                        new RBNode(false, lr.right(), k, v, r)
                    );
                }
            }
            if (r instanceof RBNode rn && rn.red()) {
                if (rn.left() instanceof RBNode rl && rl.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, l, k, v, rl.left()),
                        rl.key(),
                        rl.val(),
                        new RBNode(false, rl.right(), rn.key(), rn.val(), rn.right())
                    );
                }
                if (rn.right() instanceof RBNode rr && rr.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, l, k, v, rn.left()),
                        rn.key(),
                        rn.val(),
                        new RBNode(false, rr.left(), rr.key(), rr.val(), rr.right())
                    );
                }
            }
        }
        return new RBNode(red, l, k, v, r);
    }

    private static RBMap ins(RBMap t, int k, int v) {
        if (t instanceof RBNode n) {
            if (k < n.key()) {
                return balance(n.red(), ins(n.left(), k, v), n.key(), n.val(), n.right());
            }
            if (k > n.key()) {
                return balance(n.red(), n.left(), n.key(), n.val(), ins(n.right(), k, v));
            }
            return new RBNode(n.red(), n.left(), k, v, n.right());
        }
        return new RBNode(true, LEAF, k, v, LEAF);
    }

    private static RBMap mapInsert(RBMap t, int k, int v) {
        RBMap res = ins(t, k, v);
        if (res instanceof RBNode n) {
            return new RBNode(false, n.left(), n.key(), n.val(), n.right());
        }
        return res;
    }

    private static int mapGet(RBMap t, int k) {
        RBMap cur = t;
        while (cur instanceof RBNode n) {
            if (k < n.key()) {
                cur = n.left();
            } else if (k > n.key()) {
                cur = n.right();
            } else {
                return n.val();
            }
        }
        return 0;
    }

    private static List<Event> mergeSort(List<Event> events) {
        int len = events.size();
        if (len <= 1) {
            return events;
        }
        int mid = len / 2;
        List<Event> left = mergeSort(events.subList(0, mid));
        List<Event> right = mergeSort(events.subList(mid, len));
        List<Event> out = new ArrayList<>(len);
        int i = 0;
        int j = 0;
        while (i < left.size() && j < right.size()) {
            if (left.get(i).x() <= right.get(j).x()) {
                out.add(left.get(i++));
            } else {
                out.add(right.get(j++));
            }
        }
        while (i < left.size()) {
            out.add(left.get(i++));
        }
        while (j < right.size()) {
            out.add(right.get(j++));
        }
        return List.copyOf(out);
    }

    private static List<Event> buildEvents(int rectCount) {
        return IntStream.range(0, rectCount)
            .boxed()
            .flatMap(i -> {
                int x1 = Math.floorMod(i * 37 + 11, 420);
                int y1 = Math.floorMod(i * 53 + 7, 420);
                int w = 10 + Math.floorMod(i * 19 + 3, 70);
                int h = 10 + Math.floorMod(i * 23 + 5, 70);
                return Stream.of(
                    new Event(x1, y1, y1 + h, 1),
                    new Event(x1 + w, y1, y1 + h, -1)
                );
            })
            .toList();
    }

    private static int run(List<Event> events, int count) {
        int m = Math.min(Math.max(0, count) * 2, events.size());
        List<Event> sorted = mergeSort(events.subList(0, m));
        int prevX = 0;
        long active = 0L;
        long area = 0L;
        RBMap cover = LEAF;
        for (Event ev : sorted) {
            long dx = ev.x() - prevX;
            area = Math.floorMod(area + dx * active, MOD);
            for (int y = ev.y1(); y < ev.y2(); y++) {
                int c = mapGet(cover, y);
                int c2 = c + ev.delta();
                cover = mapInsert(cover, y, c2);
                if (c == 0 && c2 > 0) {
                    active++;
                } else if (c > 0 && c2 == 0) {
                    active--;
                }
            }
            prevX = ev.x();
        }
        return (int) area;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Event> events = buildEvents(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(events, count);
        };
    }
}
