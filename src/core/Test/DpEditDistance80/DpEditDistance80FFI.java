package ffi.Test.DpEditDistance80;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DpEditDistance80FFIFfi {
    private DpEditDistance80FFIFfi() {}

    private static List<Integer> mkCodes(int seed, int len) {
        int n = Math.max(0, len);
        return IntStream.range(0, n)
            .mapToObj(i -> 97 + Math.floorMod(i * seed + 7, 13))
            .toList();
    }

    private static List<Integer> nextRow(int i, int ca, List<Integer> b, List<Integer> prev) {
        int n = b.size();
        List<Integer> row = new ArrayList<>(n + 1);
        row.add(i);
        int left = i;
        for (int idx = 0; idx < n; idx++) {
            int cb = b.get(idx);
            int diag = prev.get(idx);
            int up = prev.get(idx + 1);
            int cost = ca == cb ? diag : 1 + Math.min(diag, Math.min(up, left));
            row.add(cost);
            left = cost;
        }
        return List.copyOf(row);
    }

    private static int editDistance(List<Integer> a, List<Integer> b) {
        List<Integer> row = IntStream.rangeClosed(0, b.size()).boxed().toList();
        for (int i = 0; i < a.size(); i++) {
            row = nextRow(i + 1, a.get(i), b, row);
        }
        return row.get(row.size() - 1);
    }

    public static Function<Object, Object> makeAction(int size) {
        int len = Math.max(0, size);
        final List<Integer> a = mkCodes(5, len);
        final List<Integer> b = mkCodes(9, len);
        final List<Integer> c = mkCodes(11, len);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), a.size());
            List<Integer> sa = k == a.size() ? a : a.subList(0, k);
            List<Integer> sb = k == b.size() ? b : b.subList(0, k);
            List<Integer> sc = k == c.size() ? c : c.subList(0, k);
            int d1 = editDistance(sa, sb);
            int d2 = editDistance(sb, sc);
            int d3 = editDistance(sa, sc);
            return d1 * 10000 + d2 * 100 + d3;
        };
    }
}
