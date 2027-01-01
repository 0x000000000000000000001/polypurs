package ffi.Test.PerceusNQueens9;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusNQueens9FFICheatcodeFfi {
    private PerceusNQueens9FFICheatcodeFfi() {}

    private static int solve(int n, int row, int[] placed) {
        if (row == n) {
            return 1;
        }
        int count = 0;
        for (int q = 1; q <= n; q++) {
            boolean ok = true;
            for (int i = 0; i < row; i++) {
                int d = row - i;
                int p = placed[i];
                if (p == q || p == q + d || p == q - d) {
                    ok = false;
                    break;
                }
            }
            if (ok) {
                placed[row] = q;
                count += solve(n, row + 1, placed);
            }
        }
        return count;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int n = Math.max(0, (Integer) countObj);
            int[] placed = new int[n];
            return solve(n, 0, placed);
        };
    }
}
