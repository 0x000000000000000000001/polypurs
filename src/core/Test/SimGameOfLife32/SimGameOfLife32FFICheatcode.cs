using System;

namespace Test.SimGameOfLife32FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;
    private const int GridSize = 32;
    private const int Total = GridSize * GridSize;

    private static byte[] BuildGrid()
    {
        byte[] outArr = new byte[Total];
        for (int i = 0; i < Total; i++)
        {
            outArr[i] = (byte)((i * 17 + 3) % 5 < 2 ? 1 : 0);
        }
        return outArr;
    }

    public static Func<object, object> MakeAction(int size)
    {
        byte[] initial = BuildGrid();

        return countObj =>
        {
            int gens = (int)countObj;
            if (gens < 0) gens = 0;
            const int mask = GridSize - 1;
            Span<byte> cur = stackalloc byte[Total];
            Span<byte> nxt = stackalloc byte[Total];
            initial.CopyTo(cur);

            for (int g = 0; g < gens; g++)
            {
                for (int y = 0; y < GridSize; y++)
                {
                    int ym = (y == 0 ? mask : y - 1) * GridSize;
                    int y0 = y * GridSize;
                    int yp = (y == mask ? 0 : y + 1) * GridSize;
                    for (int x = 0; x < GridSize; x++)
                    {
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
                        nxt[y0 + x] = (byte)((nb == 3 || (cur[y0 + x] == 1 && nb == 2)) ? 1 : 0);
                    }
                }
                Span<byte> tmp = cur;
                cur = nxt;
                nxt = tmp;
            }

            int acc = 0;
            for (int i = 0; i < Total; i++)
            {
                acc = (acc + cur[i] * (i + 1)) % Mod;
            }
            return acc;
        };
    }
}
