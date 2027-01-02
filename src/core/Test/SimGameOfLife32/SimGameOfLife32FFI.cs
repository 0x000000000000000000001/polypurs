using System;
using System.Linq;

namespace Test.SimGameOfLife32FFI;

public static class FFI
{
    private const int Mod = 1000003;
    private const int GridSize = 32;

    private static int[] BuildGrid(int size) =>
        Enumerable.Range(0, size * size)
            .Select(i => (i * 17 + 3) % 5 < 2 ? 1 : 0)
            .ToArray();

    private static int[] StepGrid(int size, int[] cur)
    {
        int mask = size - 1;
        return Enumerable.Range(0, size * size).Select(idx =>
        {
            int y = idx / size;
            int x = idx % size;
            int ym = (y == 0 ? mask : y - 1) * size;
            int y0 = y * size;
            int yp = (y == mask ? 0 : y + 1) * size;
            int xm = x == 0 ? mask : x - 1;
            int xp = x == mask ? 0 : x + 1;
            int nb = cur[ym + xm]
                + cur[ym + x]
                + cur[ym + xp]
                + cur[y0 + xm]
                + cur[y0 + xp]
                + cur[yp + xm]
                + cur[yp + x]
                + cur[yp + xp];
            int self = cur[y0 + x];
            return (nb == 3 || (self == 1 && nb == 2)) ? 1 : 0;
        }).ToArray();
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] initial = BuildGrid(GridSize);

        return countObj =>
        {
            int gens = (int)countObj;
            if (gens < 0) gens = 0;
            int[] finalGrid = Enumerable.Range(0, gens)
                .Aggregate(initial, (cur, _) => StepGrid(GridSize, cur));
            return finalGrid
                .Select((v, i) => (v, i))
                .Aggregate(0, (acc, p) => (acc + p.v * (p.i + 1)) % Mod);
        };
    }
}
