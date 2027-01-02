using System;

namespace Test.GameSudokuSolverFFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private static readonly int[][] AllPuzzles =
    {
        new[]
        {
            5, 3, 0, 0, 7, 0, 0, 0, 0,
            6, 0, 0, 1, 9, 5, 0, 0, 0,
            0, 9, 8, 0, 0, 0, 0, 6, 0,
            8, 0, 0, 0, 6, 0, 0, 0, 3,
            4, 0, 0, 8, 0, 3, 0, 0, 1,
            7, 0, 0, 0, 2, 0, 0, 0, 6,
            0, 6, 0, 0, 0, 0, 2, 8, 0,
            0, 0, 0, 4, 1, 9, 0, 0, 5,
            0, 0, 0, 0, 8, 0, 0, 7, 9
        },
        new[]
        {
            0, 0, 0, 2, 6, 0, 7, 0, 1,
            6, 8, 0, 0, 7, 0, 0, 9, 0,
            1, 9, 0, 0, 0, 4, 5, 0, 0,
            8, 2, 0, 1, 0, 0, 0, 4, 0,
            0, 0, 4, 6, 0, 2, 9, 0, 0,
            0, 5, 0, 0, 0, 3, 0, 2, 8,
            0, 0, 9, 3, 0, 0, 0, 7, 4,
            0, 4, 0, 0, 5, 0, 0, 3, 6,
            7, 0, 3, 0, 1, 8, 0, 0, 0
        },
        new[]
        {
            0, 2, 0, 6, 0, 8, 0, 0, 0,
            5, 8, 0, 0, 0, 9, 7, 0, 0,
            0, 0, 0, 0, 4, 0, 0, 0, 0,
            3, 7, 0, 0, 0, 0, 5, 0, 0,
            6, 0, 0, 0, 0, 0, 0, 0, 4,
            0, 0, 8, 0, 0, 0, 0, 1, 3,
            0, 0, 0, 0, 2, 0, 0, 0, 0,
            0, 0, 9, 8, 0, 0, 0, 3, 6,
            0, 0, 0, 3, 0, 6, 0, 9, 0
        }
    };

    private static bool Backtrack(
        int pos,
        int nemp,
        Span<int> bd,
        Span<ushort> rows,
        Span<ushort> cols,
        Span<ushort> boxes,
        ReadOnlySpan<int> emp)
    {
        if (pos >= nemp) return true;
        int cell = emp[pos];
        int r = cell / 9;
        int c = cell % 9;
        int b = (r / 3) * 3 + (c / 3);
        int used = rows[r] | cols[c] | boxes[b];
        for (int d = 1; d <= 9; d++)
        {
            ushort bit = (ushort)(1 << d);
            if ((used & bit) != 0) continue;
            bd[cell] = d;
            rows[r] |= bit;
            cols[c] |= bit;
            boxes[b] |= bit;
            if (Backtrack(pos + 1, nemp, bd, rows, cols, boxes, emp)) return true;
            bd[cell] = 0;
            rows[r] = (ushort)(rows[r] & ~bit);
            cols[c] = (ushort)(cols[c] & ~bit);
            boxes[b] = (ushort)(boxes[b] & ~bit);
        }
        return false;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int k0 = size < 0 ? 0 : (size > AllPuzzles.Length ? AllPuzzles.Length : size);
        int[][] puzzles = new int[k0][];
        for (int i = 0; i < k0; i++)
        {
            puzzles[i] = (int[])AllPuzzles[i].Clone();
        }

        return countObj =>
        {
            int count = (int)countObj;
            int np = count < 0 ? 0 : (count > puzzles.Length ? puzzles.Length : count);
            Span<int> bd = stackalloc int[81];
            Span<ushort> rows = stackalloc ushort[9];
            Span<ushort> cols = stackalloc ushort[9];
            Span<ushort> boxes = stackalloc ushort[9];
            Span<int> emp = stackalloc int[81];
            int acc = 0;

            for (int p = 0; p < np; p++)
            {
                int[] src = puzzles[p];
                src.AsSpan().CopyTo(bd);
                rows.Clear();
                cols.Clear();
                boxes.Clear();
                int nemp = 0;
                for (int i = 0; i < 81; i++)
                {
                    int v = bd[i];
                    if (v == 0)
                    {
                        emp[nemp++] = i;
                    }
                    else
                    {
                        int r = i / 9;
                        int c = i % 9;
                        int b = (r / 3) * 3 + (c / 3);
                        ushort bit = (ushort)(1 << v);
                        rows[r] |= bit;
                        cols[c] |= bit;
                        boxes[b] |= bit;
                    }
                }
                Backtrack(0, nemp, bd, rows, cols, boxes, emp);
                int sc = 0;
                for (int i = 0; i < 81; i++)
                {
                    sc = (sc * 11 + bd[i]) % ModVal;
                }
                acc = (acc * 31 + sc) % ModVal;
            }
            return acc;
        };
    }
}
