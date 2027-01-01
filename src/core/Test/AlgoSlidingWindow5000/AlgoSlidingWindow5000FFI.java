package ffi.Test.AlgoSlidingWindow5000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class AlgoSlidingWindow5000FFIFfi {
    private static final long MOD = 1_000_003L;

    private AlgoSlidingWindow5000FFIFfi() {}

    private record ListNode(int head, ListNode tail) {}

    private record SplitPair(ListNode first, ListNode second) {}

    private static ListNode revList(ListNode list) {
        ListNode acc = null;
        ListNode cur = list;
        while (cur != null) {
            acc = new ListNode(cur.head(), acc);
            cur = cur.tail();
        }
        return acc;
    }

    private static SplitPair splitHalf(ListNode list, int len) {
        int half = len / 2;
        ListNode firstRev = null;
        ListNode cur = list;
        for (int i = 0; i < half; i++) {
            firstRev = new ListNode(cur.head(), firstRev);
            cur = cur.tail();
        }
        return new SplitPair(revList(firstRev), revList(cur));
    }

    // Pure functional balanced two-list deque (Okasaki Banker's deque).
    private record Deque(ListNode front, int flen, ListNode back, int blen) {
        static final Deque EMPTY = new Deque(null, 0, null, 0);

        static Deque check(ListNode front, int flen, ListNode back, int blen) {
            if (flen == 0 && blen > 1) {
                SplitPair sp = splitHalf(back, blen);
                int newBlen = blen / 2;
                int newFlen = blen - newBlen;
                return new Deque(sp.second(), newFlen, sp.first(), newBlen);
            }
            if (blen == 0 && flen > 1) {
                SplitPair sp = splitHalf(front, flen);
                int newFlen = flen / 2;
                int newBlen = flen - newFlen;
                return new Deque(sp.first(), newFlen, sp.second(), newBlen);
            }
            return new Deque(front, flen, back, blen);
        }

        int peekFront() {
            if (front != null) {
                return front.head();
            }
            if (back != null) {
                return back.head();
            }
            return -1;
        }

        int peekBack() {
            if (back != null) {
                return back.head();
            }
            if (front != null) {
                return front.head();
            }
            return -1;
        }

        Deque popFront() {
            if (front != null) {
                return check(front.tail(), flen - 1, back, blen);
            }
            return EMPTY;
        }

        Deque popBack() {
            if (back != null) {
                return check(front, flen, back.tail(), blen - 1);
            }
            return EMPTY;
        }

        Deque pushBack(int x) {
            return check(front, flen, new ListNode(x, back), blen + 1);
        }
    }

    private static Deque popBackLe(Deque deq, int v, List<Integer> xs) {
        Deque cur = deq;
        while (true) {
            int idx = cur.peekBack();
            if (idx >= 0 && xs.get(idx) <= v) {
                cur = cur.popBack();
            } else {
                return cur;
            }
        }
    }

    private static long slidingWindowMax(int k, List<Integer> xs, int n) {
        Deque deq = Deque.EMPTY;
        long acc = 0L;
        for (int i = 0; i < n; i++) {
            int v = xs.get(i);
            int frontIdx = deq.peekFront();
            if (frontIdx >= 0 && i >= k && frontIdx <= i - k) {
                deq = deq.popFront();
            }
            deq = popBackLe(deq, v, xs).pushBack(i);
            if (i + 1 >= k) {
                int bestIdx = deq.peekFront();
                acc = Math.floorMod(acc + xs.get(bestIdx), MOD);
            }
        }
        return acc;
    }

    private static long largestRect(List<Integer> heights, int n) {
        ListNode stk = null;
        long best = 0L;
        for (int i = 0; i <= n; i++) {
            int h = i < n ? heights.get(i) : 0;
            while (stk != null && heights.get(stk.head()) > h) {
                long topH = heights.get(stk.head());
                ListNode rest = stk.tail();
                long width = (rest == null) ? i : (i - rest.head() - 1);
                long area = topH * width;
                if (area > best) {
                    best = area;
                }
                stk = rest;
            }
            stk = new ListNode(i, stk);
        }
        return best;
    }

    private static List<Integer> buildXs(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> 1 + Math.floorMod(i * 73 + 19, 1000))
            .toList();
    }

    private static int run(List<Integer> xs, int count) {
        int n = Math.min(Math.max(0, count), xs.size());
        long s1 = slidingWindowMax(64, xs, n);
        long s2 = largestRect(xs, n);
        return (int) Math.floorMod(s1 + s2, MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> xs = buildXs(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(xs, count);
        };
    }
}
