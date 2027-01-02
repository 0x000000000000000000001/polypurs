using System;

namespace Test.NumImageBlur32FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    public static Func<object, object> MakeAction(int size)
    {
        int sz0 = size < 0 ? 0 : size;
        int total0 = sz0 * sz0;
        int[] src = new int[total0];
        for (int i = 0; i < total0; i++)
        {
            src[i] = (i * 53 + 17) % 256;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int sz = count < 0 ? 0 : (count > sz0 ? sz0 : count);
            if (sz < 3 || src.Length < sz * sz) return 0;

            int[] blur = new int[sz * sz];
            int limit = sz - 1;
            for (int y = 1; y < limit; y++)
            {
                int r0 = (y - 1) * sz;
                int r1 = y * sz;
                int r2 = (y + 1) * sz;
                for (int x = 1; x < limit; x++)
                {
                    blur[r1 + x] = (src[r0 + x - 1]
                        + src[r0 + x] * 2
                        + src[r0 + x + 1]
                        + src[r1 + x - 1] * 2
                        + src[r1 + x] * 4
                        + src[r1 + x + 1] * 2
                        + src[r2 + x - 1]
                        + src[r2 + x] * 2
                        + src[r2 + x + 1]) >> 4;
                }
            }

            int acc = 0;
            for (int y = 1; y < limit; y++)
            {
                int r0 = (y - 1) * sz;
                int r1 = y * sz;
                int r2 = (y + 1) * sz;
                for (int x = 1; x < limit; x++)
                {
                    int gx = (blur[r0 + x + 1] + blur[r1 + x + 1] * 2 + blur[r2 + x + 1])
                        - (blur[r0 + x - 1] + blur[r1 + x - 1] * 2 + blur[r2 + x - 1]);
                    int gy = (blur[r2 + x - 1] + blur[r2 + x] * 2 + blur[r2 + x + 1])
                        - (blur[r0 + x - 1] + blur[r0 + x] * 2 + blur[r0 + x + 1]);
                    int mag = (gx < 0 ? -gx : gx) + (gy < 0 ? -gy : gy);
                    acc = (acc * 3 + mag) % ModVal;
                }
            }
            return acc;
        };
    }
}
