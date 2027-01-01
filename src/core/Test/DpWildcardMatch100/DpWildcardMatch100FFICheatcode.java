package ffi.Test.DpWildcardMatch100;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DpWildcardMatch100FFICheatcodeFfi {
    private DpWildcardMatch100FFICheatcodeFfi() {}

    private static final class Fixtures {
        final int[][] texts;
        final int[][] patterns;

        Fixtures(int[][] texts, int[][] patterns) {
            this.texts = texts;
            this.patterns = patterns;
        }
    }

    private static Fixtures buildFixtures(int pairCount) {
        int n = Math.max(0, pairCount);
        int[][] texts = new int[n][100];
        int[][] patterns = new int[n][66];
        for (int s = 0; s < n; s++) {
            int[] txt = texts[s];
            for (int i = 0; i < 100; i++) {
                txt[i] = 2 + (i * 3 + s) % 4;
            }
            int[] pat = patterns[s];
            for (int j = 0; j < 66; j++) {
                if (j == 65 || j % 11 == 0) {
                    pat[j] = 0;
                } else if (j % 7 == 0) {
                    pat[j] = 1;
                } else {
                    int bump = s % 3 == 0 && j == 50 ? 1 : 0;
                    pat[j] = 2 + (j * 3 + s + bump) % 4;
                }
            }
        }
        return new Fixtures(texts, patterns);
    }

    private static boolean wcMatch(int[] t, int[] p) {
        int n = t.length;
        int m = p.length;
        boolean[] prev = new boolean[m + 1];
        boolean[] curr = new boolean[m + 1];
        prev[0] = true;
        int j = 1;
        while (j <= m && p[j - 1] == 0) {
            prev[j] = true;
            j++;
        }
        for (int i = 1; i <= n; i++) {
            curr[0] = false;
            int tc = t[i - 1];
            for (int col = 1; col <= m; col++) {
                int pc = p[col - 1];
                if (pc == 0) {
                    curr[col] = prev[col] || curr[col - 1];
                } else if (pc == 1 || pc == tc) {
                    curr[col] = prev[col - 1];
                } else {
                    curr[col] = false;
                }
            }
            boolean[] tmp = prev;
            prev = curr;
            curr = tmp;
        }
        return prev[m];
    }

    public static Function<Object, Object> makeAction(int size) {
        final Fixtures fixtures = buildFixtures(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), fixtures.texts.length);
            int acc = 0;
            for (int i = 0; i < k; i++) {
                acc = acc * 2 + (wcMatch(fixtures.texts[i], fixtures.patterns[i]) ? 1 : 0);
            }
            return acc;
        };
    }
}
