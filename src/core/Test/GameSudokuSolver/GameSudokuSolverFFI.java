package ffi.Test.GameSudokuSolver;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GameSudokuSolverFFIFfi {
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

    private GameSudokuSolverFFIFfi() {}

    private record State(int[] board, int[] rows, int[] cols, int[] boxes) {}

    private static int boxOf(int r, int c) {
        return (r / 3) * 3 + (c / 3);
    }

    private static State place(State st, int cell, int r, int c, int b, int d, int bit) {
        int[] nextBoard = st.board().clone();
        int[] nextRows = st.rows().clone();
        int[] nextCols = st.cols().clone();
        int[] nextBoxes = st.boxes().clone();
        nextBoard[cell] = d;
        nextRows[r] |= bit;
        nextCols[c] |= bit;
        nextBoxes[b] |= bit;
        return new State(nextBoard, nextRows, nextCols, nextBoxes);
    }

    private static int[] backtrack(List<Integer> empties, int pos, State st) {
        if (pos >= empties.size()) {
            return st.board();
        }
        int cell = empties.get(pos);
        int r = cell / 9;
        int c = cell % 9;
        int b = boxOf(r, c);
        int used = st.rows()[r] | st.cols()[c] | st.boxes()[b];
        for (int d = 1; d <= 9; d++) {
            int bit = 1 << d;
            if ((used & bit) == 0) {
                int[] solved = backtrack(empties, pos + 1, place(st, cell, r, c, b, d, bit));
                if (solved != null) {
                    return solved;
                }
            }
        }
        return null;
    }

    private static long solveSudoku(int[] puzzle) {
        State st = new State(puzzle.clone(), new int[9], new int[9], new int[9]);
        List<Integer> emptiesMut = new ArrayList<>();
        for (int idx = 0; idx < 81; idx++) {
            int v = puzzle[idx];
            if (v == 0) {
                emptiesMut.add(idx);
            } else {
                int r = idx / 9;
                int c = idx % 9;
                int b = boxOf(r, c);
                st = place(st, idx, r, c, b, v, 1 << v);
            }
        }
        List<Integer> empties = List.copyOf(emptiesMut);
        int[] solved = backtrack(empties, 0, st);
        int[] out = solved != null ? solved : puzzle;
        long acc = 0L;
        for (int v : out) {
            acc = Math.floorMod(acc * 11L + v, MOD);
        }
        return acc;
    }

    private static int run(List<int[]> puzzles, int count) {
        int k = Math.min(Math.max(0, count), puzzles.size());
        long acc = 0L;
        for (int i = 0; i < k; i++) {
            acc = Math.floorMod(acc * 31L + solveSudoku(puzzles.get(i)), MOD);
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        int k = Math.min(Math.max(0, size), PUZZLES.length);
        List<int[]> list = new ArrayList<>(k);
        for (int i = 0; i < k; i++) {
            list.add(PUZZLES[i].clone());
        }
        final List<int[]> puzzles = List.copyOf(list);
        return countObj -> {
            int count = (Integer) countObj;
            return run(puzzles, count);
        };
    }
}
