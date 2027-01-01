package ffi.Test.GameSudokuSolver;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GameSudokuSolverFFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private static final int[][] PUZZLES = {
        {
            5, 3, 0, 0, 7, 0, 0, 0, 0, 6, 0, 0, 1, 9, 5, 0, 0, 0, 0, 9, 8, 0, 0, 0, 0, 6, 0,
            8, 0, 0, 0, 6, 0, 0, 0, 3, 4, 0, 0, 8, 0, 3, 0, 0, 1, 7, 0, 0, 0, 2, 0, 0, 0, 6,
            0, 6, 0, 0, 0, 0, 2, 8, 0, 0, 0, 0, 4, 1, 9, 0, 0, 5, 0, 0, 0, 0, 8, 0, 0, 7, 9
        },
        {
            0, 0, 0, 2, 6, 0, 7, 0, 1, 6, 8, 0, 0, 7, 0, 0, 9, 0, 1, 9, 0, 0, 0, 4, 5, 0, 0,
            8, 2, 0, 1, 0, 0, 0, 4, 0, 0, 0, 4, 6, 0, 2, 9, 0, 0, 0, 5, 0, 0, 0, 3, 0, 2, 8,
            0, 0, 9, 3, 0, 0, 0, 7, 4, 0, 4, 0, 0, 5, 0, 0, 3, 6, 7, 0, 3, 0, 1, 8, 0, 0, 0
        },
        {
            0, 2, 0, 6, 0, 8, 0, 0, 0, 5, 8, 0, 0, 0, 9, 7, 0, 0, 0, 0, 0, 0, 4, 0, 0, 0, 0,
            3, 7, 0, 0, 0, 0, 5, 0, 0, 6, 0, 0, 0, 0, 0, 0, 0, 4, 0, 0, 8, 0, 0, 0, 0, 1, 3,
            0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 9, 8, 0, 0, 0, 3, 6, 0, 0, 0, 3, 0, 6, 0, 9, 0
        }
    };

    private GameSudokuSolverFFICheatcodeFfi() {}

    private static boolean sudBt(
        int pos,
        int nemp,
        int[] bd,
        int[] rows,
        int[] cols,
        int[] boxes,
        int[] emp
    ) {
        if (pos >= nemp) {
            return true;
        }
        int cell = emp[pos];
        int r = cell / 9;
        int c = cell % 9;
        int b = (r / 3) * 3 + (c / 3);
        int used = rows[r] | cols[c] | boxes[b];
        for (int d = 1; d <= 9; d++) {
            int bit = 1 << d;
            if ((used & bit) != 0) {
                continue;
            }
            bd[cell] = d;
            rows[r] |= bit;
            cols[c] |= bit;
            boxes[b] |= bit;
            if (sudBt(pos + 1, nemp, bd, rows, cols, boxes, emp)) {
                return true;
            }
            bd[cell] = 0;
            rows[r] &= ~bit;
            cols[c] &= ~bit;
            boxes[b] &= ~bit;
        }
        return false;
    }

    private static int run(int[][] puzzles, int count) {
        int np = Math.min(Math.max(0, count), puzzles.length);
        int[] bd = new int[81];
        int[] rows = new int[9];
        int[] cols = new int[9];
        int[] boxes = new int[9];
        int[] emp = new int[81];
        long acc = 0L;
        for (int p = 0; p < np; p++) {
            System.arraycopy(puzzles[p], 0, bd, 0, 81);
            for (int i = 0; i < 9; i++) {
                rows[i] = 0;
                cols[i] = 0;
                boxes[i] = 0;
            }
            int nemp = 0;
            for (int i = 0; i < 81; i++) {
                int v = bd[i];
                if (v == 0) {
                    emp[nemp++] = i;
                } else {
                    int r = i / 9;
                    int c = i % 9;
                    int b = (r / 3) * 3 + (c / 3);
                    int bit = 1 << v;
                    rows[r] |= bit;
                    cols[c] |= bit;
                    boxes[b] |= bit;
                }
            }
            sudBt(0, nemp, bd, rows, cols, boxes, emp);
            long sc = 0L;
            for (int i = 0; i < 81; i++) {
                sc = (sc * 11L + bd[i]) % MOD;
            }
            acc = (acc * 31L + sc) % MOD;
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        int k = Math.min(Math.max(0, size), PUZZLES.length);
        final int[][] puzzles = new int[k][];
        for (int i = 0; i < k; i++) {
            puzzles[i] = PUZZLES[i].clone();
        }
        return countObj -> {
            int count = (Integer) countObj;
            return run(puzzles, count);
        };
    }
}
