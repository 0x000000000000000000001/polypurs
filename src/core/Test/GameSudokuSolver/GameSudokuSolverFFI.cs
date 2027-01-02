using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.GameSudokuSolverFFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private static readonly ImmutableArray<ImmutableArray<int>> Puzzles = ImmutableArray.Create(
        ImmutableArray.Create(
            5, 3, 0, 0, 7, 0, 0, 0, 0,
            6, 0, 0, 1, 9, 5, 0, 0, 0,
            0, 9, 8, 0, 0, 0, 0, 6, 0,
            8, 0, 0, 0, 6, 0, 0, 0, 3,
            4, 0, 0, 8, 0, 3, 0, 0, 1,
            7, 0, 0, 0, 2, 0, 0, 0, 6,
            0, 6, 0, 0, 0, 0, 2, 8, 0,
            0, 0, 0, 4, 1, 9, 0, 0, 5,
            0, 0, 0, 0, 8, 0, 0, 7, 9),
        ImmutableArray.Create(
            0, 0, 0, 2, 6, 0, 7, 0, 1,
            6, 8, 0, 0, 7, 0, 0, 9, 0,
            1, 9, 0, 0, 0, 4, 5, 0, 0,
            8, 2, 0, 1, 0, 0, 0, 4, 0,
            0, 0, 4, 6, 0, 2, 9, 0, 0,
            0, 5, 0, 0, 0, 3, 0, 2, 8,
            0, 0, 9, 3, 0, 0, 0, 7, 4,
            0, 4, 0, 0, 5, 0, 0, 3, 6,
            7, 0, 3, 0, 1, 8, 0, 0, 0),
        ImmutableArray.Create(
            0, 2, 0, 6, 0, 8, 0, 0, 0,
            5, 8, 0, 0, 0, 9, 7, 0, 0,
            0, 0, 0, 0, 4, 0, 0, 0, 0,
            3, 7, 0, 0, 0, 0, 5, 0, 0,
            6, 0, 0, 0, 0, 0, 0, 0, 4,
            0, 0, 8, 0, 0, 0, 0, 1, 3,
            0, 0, 0, 0, 2, 0, 0, 0, 0,
            0, 0, 9, 8, 0, 0, 0, 3, 6,
            0, 0, 0, 3, 0, 6, 0, 9, 0));

    private static readonly ImmutableArray<ushort> ZeroMasks =
        ImmutableArray.Create<ushort>(0, 0, 0, 0, 0, 0, 0, 0, 0);

    private readonly record struct State(
        ImmutableArray<int> Board,
        ImmutableArray<ushort> Rows,
        ImmutableArray<ushort> Cols,
        ImmutableArray<ushort> Boxes);

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static int BoxOf(int r, int c) => (r / 3) * 3 + (c / 3);

    private static State Place(State st, int cell, int r, int c, int b, int d, ushort bit) =>
        new State(
            st.Board.SetItem(cell, d),
            st.Rows.SetItem(r, (ushort)(st.Rows[r] | bit)),
            st.Cols.SetItem(c, (ushort)(st.Cols[c] | bit)),
            st.Boxes.SetItem(b, (ushort)(st.Boxes[b] | bit)));

    private static ImmutableArray<int> TryDigit(
        int d,
        int cell,
        int r,
        int c,
        int b,
        ushort used,
        int pos,
        ImmutableArray<int> empties,
        State st)
    {
        if (d > 9) return default;
        ushort bit = (ushort)(1 << d);
        if ((used & bit) != 0)
        {
            return TryDigit(d + 1, cell, r, c, b, used, pos, empties, st);
        }
        var solved = Backtrack(pos + 1, empties, Place(st, cell, r, c, b, d, bit));
        return !solved.IsDefault
            ? solved
            : TryDigit(d + 1, cell, r, c, b, used, pos, empties, st);
    }

    private static ImmutableArray<int> Backtrack(int pos, ImmutableArray<int> empties, State st)
    {
        if (pos >= empties.Length) return st.Board;
        int cell = empties[pos];
        int r = cell / 9;
        int c = cell % 9;
        int b = BoxOf(r, c);
        ushort used = (ushort)(st.Rows[r] | st.Cols[c] | st.Boxes[b]);
        return TryDigit(1, cell, r, c, b, used, pos, empties, st);
    }

    private static int SolveSudoku(ImmutableArray<int> puzzle)
    {
        var init = new State(puzzle, ZeroMasks, ZeroMasks, ZeroMasks);
        var (st, empties) = Enumerable.Range(0, 81).Aggregate(
            (State: init, Empties: ImmutableList<int>.Empty),
            (acc, idx) =>
            {
                int v = puzzle[idx];
                if (v == 0)
                {
                    return (acc.State, acc.Empties.Add(idx));
                }
                int r = idx / 9;
                int c = idx % 9;
                int b = BoxOf(r, c);
                ushort bit = (ushort)(1 << v);
                return (Place(acc.State, idx, r, c, b, v, bit), acc.Empties);
            });
        var solved = Backtrack(0, empties.ToImmutableArray(), st);
        var board = solved.IsDefault ? puzzle : solved;
        return board.Aggregate(0, (acc, v) => Mod(acc * 11 + v, ModVal));
    }

    public static Func<object, object> MakeAction(int size)
    {
        int k0 = size < 0 ? 0 : (size > Puzzles.Length ? Puzzles.Length : size);
        var fixture = Puzzles.Take(k0).ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > fixture.Length ? fixture.Length : count);
            return fixture.Take(k).Aggregate(0, (acc, p) => Mod(acc * 31 + SolveSudoku(p), ModVal));
        };
    }
}
