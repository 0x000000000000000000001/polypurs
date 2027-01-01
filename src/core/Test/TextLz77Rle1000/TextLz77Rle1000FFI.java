package ffi.Test.TextLz77Rle1000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (ADT tokens and persistent cons list); fixtures are prepared once in makeAction.
public final class TextLz77Rle1000FFIFfi {
    private TextLz77Rle1000FFIFfi() {}

    private sealed interface Token permits Literal, Match {}

    private record Literal(int value) implements Token {}
    private record Match(int dist, int len) implements Token {}

    private record ListNode(int head, ListNode tail) {}

    private record BestMatch(int dist, int len) {}

    private static int nthFromHead(ListNode list, int idx) {
        ListNode cur = list;
        int rem = idx;
        while (cur != null) {
            if (rem == 0) {
                return cur.head();
            }
            rem--;
            cur = cur.tail();
        }
        return 0;
    }

    private static List<Integer> revToList(ListNode list) {
        ListNode rev = null;
        int count = 0;
        ListNode cur = list;
        while (cur != null) {
            rev = new ListNode(cur.head(), rev);
            count++;
            cur = cur.tail();
        }
        List<Integer> out = new ArrayList<>(count);
        while (rev != null) {
            out.add(rev.head());
            rev = rev.tail();
        }
        return out;
    }

    private static int matchLen(List<Integer> input, int p1, int p2) {
        int n = input.size();
        int acc = 0;
        while (acc < 18 && p2 + acc < n && input.get(p1 + acc).intValue() == input.get(p2 + acc).intValue()) {
            acc++;
        }
        return acc;
    }

    private static BestMatch findBest(List<Integer> input, int pos) {
        int winStart = Math.max(0, pos - 64);
        int bestDist = 0;
        int bestLen = 0;
        for (int cur = winStart; cur < pos; cur++) {
            int l = matchLen(input, cur, pos);
            if (l > bestLen) {
                bestLen = l;
                bestDist = pos - cur;
            }
        }
        return new BestMatch(bestDist, bestLen);
    }

    private static List<Token> compress(List<Integer> input) {
        return compressGo(input, 0, new ArrayList<>());
    }

    private static List<Token> compressGo(List<Integer> input, int pos, List<Token> acc) {
        if (pos >= input.size()) {
            return acc;
        }
        BestMatch best = findBest(input, pos);
        if (best.len() >= 3) {
            acc.add(new Match(best.dist(), best.len()));
            return compressGo(input, pos + best.len(), acc);
        }
        acc.add(new Literal(input.get(pos).intValue()));
        return compressGo(input, pos + 1, acc);
    }

    private static List<Integer> decompress(List<Token> tokens) {
        ListNode revList = null;
        for (Token tok : tokens) {
            if (tok instanceof Literal lit) {
                revList = new ListNode(lit.value(), revList);
            } else {
                Match m = (Match) tok;
                for (int i = 0; i < m.len(); i++) {
                    int v = nthFromHead(revList, m.dist() - 1);
                    revList = new ListNode(v, revList);
                }
            }
        }
        return revToList(revList);
    }

    private static long checksum(List<Integer> xs) {
        long acc = 0L;
        for (Integer v : xs) {
            acc = (acc * 31L + v.intValue()) % 1_000_003L;
        }
        return acc;
    }

    private static List<Integer> mkInput(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                int blk = Math.floorMod(i, 32);
                if (blk < 16) {
                    return 65 + Math.floorMod(blk, 6);
                }
                return 65 + Math.floorMod(i * 7 + blk, 12);
            })
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Integer> input = mkInput(n);
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), input.size());
            List<Integer> slice = (k == input.size()) ? input : input.subList(0, k);
            List<Token> toks = compress(slice);
            List<Integer> rt = decompress(toks);
            return (int) (((long) toks.size() * 17L + checksum(rt)) % 1_000_003L);
        };
    }
}
