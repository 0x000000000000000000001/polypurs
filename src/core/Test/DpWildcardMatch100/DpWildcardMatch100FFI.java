package ffi.Test.DpWildcardMatch100;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DpWildcardMatch100FFIFfi {
    private DpWildcardMatch100FFIFfi() {}

    private record Pair(List<Integer> text, List<Integer> pattern) {}

    private static List<Pair> buildPairs(int pairCount) {
        int n = Math.max(0, pairCount);
        return IntStream.range(0, n)
            .mapToObj(seed -> {
                List<Integer> txt = IntStream.range(0, 100)
                    .mapToObj(i -> 2 + Math.floorMod(i * 3 + seed, 4))
                    .toList();
                List<Integer> pat = IntStream.range(0, 66)
                    .mapToObj(j -> {
                        if (j == 65 || Math.floorMod(j, 11) == 0) {
                            return 0;
                        }
                        if (Math.floorMod(j, 7) == 0) {
                            return 1;
                        }
                        int bump = Math.floorMod(seed, 3) == 0 && j == 50 ? 1 : 0;
                        return 2 + Math.floorMod(j * 3 + seed + bump, 4);
                    })
                    .toList();
                return new Pair(txt, pat);
            })
            .toList();
    }

    private static List<Boolean> initRow(List<Integer> pat) {
        int m = pat.size();
        List<Boolean> row = new ArrayList<>(m + 1);
        row.add(Boolean.TRUE);
        boolean allStars = true;
        for (int j = 0; j < m; j++) {
            allStars = allStars && pat.get(j) == 0;
            row.add(allStars);
        }
        return List.copyOf(row);
    }

    private static List<Boolean> stepRow(int tc, List<Integer> pat, List<Boolean> prev) {
        int m = pat.size();
        List<Boolean> row = new ArrayList<>(m + 1);
        row.add(Boolean.FALSE);
        boolean left = false;
        for (int idx = 0; idx < m; idx++) {
            int pc = pat.get(idx);
            boolean ok;
            if (pc == 0) {
                ok = prev.get(idx + 1) || left;
            } else if (pc == 1 || pc == tc) {
                ok = prev.get(idx);
            } else {
                ok = false;
            }
            row.add(ok);
            left = ok;
        }
        return List.copyOf(row);
    }

    private static boolean wildcardMatch(List<Integer> text, List<Integer> pat) {
        List<Boolean> row = initRow(pat);
        for (int i = 0; i < text.size(); i++) {
            row = stepRow(text.get(i), pat, row);
        }
        return row.get(row.size() - 1);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Pair> pairs = buildPairs(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), pairs.size());
            int acc = 0;
            for (int i = 0; i < k; i++) {
                Pair pair = pairs.get(i);
                acc = acc * 2 + (wildcardMatch(pair.text(), pair.pattern()) ? 1 : 0);
            }
            return acc;
        };
    }
}
