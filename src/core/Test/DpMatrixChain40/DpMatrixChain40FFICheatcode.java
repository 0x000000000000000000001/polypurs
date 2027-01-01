package ffi.Test.DpMatrixChain40;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DpMatrixChain40FFICheatcodeFfi {
    private static final int MOD = 1_000_003;

    private DpMatrixChain40FFICheatcodeFfi() {}

    private static int[] buildDims(int size) {
        int n = Math.max(0, size);
        int[] dims = new int[n + 1];
        for (int i = 0; i <= n; i++) {
            dims[i] = 5 + (i * 17 + 11) % 43;
        }
        return dims;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int[] dims = buildDims(size);
        return countObj -> {
            int maxN = Math.max(0, dims.length - 1);
            int n = Math.min(Math.max(0, (Integer) countObj), maxN);
            if (n <= 1) {
                return 0;
            }
            int[] dp = new int[n * n];
            for (int cl = 2; cl <= n; cl++) {
                int maxI = n - cl;
                for (int i = 0; i <= maxI; i++) {
                    int j = i + cl - 1;
                    int best = 1_000_000_000;
                    int di = dims[i];
                    int dj1 = dims[j + 1];
                    int rowI = i * n;
                    for (int k = i; k < j; k++) {
                        int cost = dp[rowI + k] + dp[(k + 1) * n + j] + di * dims[k + 1] * dj1;
                        if (cost < best) {
                            best = cost;
                        }
                    }
                    dp[rowI + j] = best;
                }
            }
            return dp[n - 1] % MOD;
        };
    }
}
