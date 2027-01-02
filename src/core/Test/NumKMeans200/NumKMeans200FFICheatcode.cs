using System;

namespace Test.NumKMeans200FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        double[] pxArr = new double[n0];
        double[] pyArr = new double[n0];
        for (int i = 0; i < n0; i++)
        {
            int cl = i & 7;
            pxArr[i] = (cl & 3) * 10.0 + (((i * 37 + 11) % 29) - 14) * 0.25;
            pyArr[i] = (cl >> 2) * 10.0 + (((i * 53 + 7) % 29) - 14) * 0.25;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > n0 ? n0 : count);
            Span<double> cx = stackalloc double[8];
            Span<double> cy = stackalloc double[8];
            cx.Clear();
            cy.Clear();
            for (int c = 0; c < 8; c++)
            {
                int idx = c * 19;
                if (idx < n)
                {
                    cx[c] = pxArr[idx];
                    cy[c] = pyArr[idx];
                }
            }

            Span<double> sx = stackalloc double[8];
            Span<double> sy = stackalloc double[8];
            Span<int> cnt = stackalloc int[8];

            for (int it = 0; it < 15; it++)
            {
                sx.Clear();
                sy.Clear();
                cnt.Clear();
                for (int i = 0; i < n; i++)
                {
                    double px = pxArr[i];
                    double py = pyArr[i];
                    int best = 0;
                    double bestD = 1.0e18;
                    for (int c = 0; c < 8; c++)
                    {
                        double dx = px - cx[c];
                        double dy = py - cy[c];
                        double d = dx * dx + dy * dy;
                        if (d < bestD)
                        {
                            bestD = d;
                            best = c;
                        }
                    }
                    sx[best] += px;
                    sy[best] += py;
                    cnt[best]++;
                }
                for (int c = 0; c < 8; c++)
                {
                    if (cnt[c] > 0)
                    {
                        double inv = 1.0 / cnt[c];
                        cx[c] = sx[c] * inv;
                        cy[c] = sy[c] * inv;
                    }
                }
            }

            double s = 0.0;
            for (int c = 0; c < 8; c++)
            {
                s += cx[c] * (c + 1) + cy[c] * 2.0;
            }
            int val = (int)Math.Floor(s * 100.0) + ModVal;
            int r = val % ModVal;
            return r < 0 ? r + ModVal : r;
        };
    }
}
