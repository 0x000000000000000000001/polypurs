using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.NumImageBlur32FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int sz0 = size < 0 ? 0 : size;
        var img = Enumerable.Range(0, sz0 * sz0)
            .Select(i => Mod(i * 53 + 17, 256))
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int sz = count < 0 ? 0 : (count > sz0 ? sz0 : count);
            if (sz < 3 || img.Length < sz * sz) return 0;

            var blur = Enumerable.Range(0, sz * sz)
                .Select(idx =>
                {
                    int y = idx / sz;
                    int x = idx % sz;
                    if (y == 0 || y + 1 >= sz || x == 0 || x + 1 >= sz) return 0;
                    int r0 = (y - 1) * sz;
                    int r1 = y * sz;
                    int r2 = (y + 1) * sz;
                    return (img[r0 + x - 1]
                        + img[r0 + x] * 2
                        + img[r0 + x + 1]
                        + img[r1 + x - 1] * 2
                        + img[r1 + x] * 4
                        + img[r1 + x + 1] * 2
                        + img[r2 + x - 1]
                        + img[r2 + x] * 2
                        + img[r2 + x + 1]) / 16;
                })
                .ToImmutableArray();

            return Enumerable.Range(1, sz - 2).Aggregate(0, (accY, y) =>
            {
                int r0 = (y - 1) * sz;
                int r1 = y * sz;
                int r2 = (y + 1) * sz;
                return Enumerable.Range(1, sz - 2).Aggregate(accY, (acc, x) =>
                {
                    int gx = (blur[r0 + x + 1] + blur[r1 + x + 1] * 2 + blur[r2 + x + 1])
                        - (blur[r0 + x - 1] + blur[r1 + x - 1] * 2 + blur[r2 + x - 1]);
                    int gy = (blur[r2 + x - 1] + blur[r2 + x] * 2 + blur[r2 + x + 1])
                        - (blur[r0 + x - 1] + blur[r0 + x] * 2 + blur[r0 + x + 1]);
                    int mag = Math.Abs(gx) + Math.Abs(gy);
                    return Mod(acc * 3 + mag, ModVal);
                });
            });
        };
    }
}
