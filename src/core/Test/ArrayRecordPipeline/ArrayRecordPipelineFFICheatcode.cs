using System;

namespace Test.ArrayRecordPipelineFFICheatcode;

public static class FFI
{
    private static readonly double[] StepWeights = { 0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875, 1.0 };
    private static readonly int[] TagOffsets = { 3, 7, 11, 13, 17, 19, 23, 29 };

    private static double Wrap16(double v)
    {
        while (v >= 16.0) v -= 32.0;
        while (v < -16.0) v += 32.0;
        return v;
    }

    public static Func<object, object> MakeAction(int seed)
    {
        int seedVal = seed;

        return roundsObj =>
        {
            int rounds = (int)roundsObj;
            int n = rounds > 0 ? rounds : 0;

            double[] sw = StepWeights;
            int[] to = TagOffsets;

            var cAct = new bool[24];
            var cEng = new double[24];
            var cTag = new int[24];
            var pW = new double[24];
            var pX = new double[24];
            var pY = new double[24];
            var pZ = new double[24];

            for (int i = 0; i < 24; i++)
            {
                cAct[i] = ((i + seedVal) & 1) == 0;
                cEng[i] = Wrap16(sw[(i * 5 + seedVal) & 7] + (((i + seedVal) & 2) == 0 ? 1.0 : -0.5));
                cTag[i] = (i * 13 + seedVal * 7) & 255;

                double w0 = sw[(i + seedVal) & 7];
                double w1 = sw[(i * 3 + seedVal) & 7];
                pW[i] = Wrap16(w0 + 0.5);
                pX[i] = Wrap16(w1 - 0.75);
                pY[i] = w0 - w1;
                pZ[i] = w0 + w1 - 0.25;
            }

            var nAct = new bool[24];
            var nEng = new double[24];
            var nTag = new int[24];
            var npW = new double[24];
            var npX = new double[24];
            var npY = new double[24];
            var npZ = new double[24];

            for (int rnd = 0; rnd < n; rnd++)
            {
                for (int i = 0; i < 24; i++)
                {
                    int pi = i > 0 ? i - 1 : 23;
                    int ni = i < 23 ? i + 1 : 0;
                    double w = sw[(i + rnd) & 7];
                    int off = to[(i * 3 + rnd) & 7];
                    bool actI = cAct[i];
                    double e = actI
                        ? cEng[i] + w + cEng[pi] - cEng[ni]
                        : cEng[i] + cEng[ni] - cEng[pi] - w;
                    nEng[i] = Wrap16(e);
                    int t = (cTag[i] ^ (cTag[pi] + cTag[ni] + off)) & 1023;
                    nTag[i] = t;
                    nAct[i] = (t & 1) == 0 || (actI != cAct[ni]);
                }

                (cAct, nAct) = (nAct, cAct);
                (cEng, nEng) = (nEng, cEng);
                (cTag, nTag) = (nTag, cTag);

                int pivot = (rnd * 7) % 24;
                cAct[pivot] = !cAct[pivot];
                cEng[pivot] = Wrap16(cEng[pivot] + 0.375);
                cTag[pivot] = unchecked(cTag[pivot] ^ (rnd * 17));

                for (int i = 0; i < 24; i++)
                {
                    int nb = i + 5;
                    if (nb >= 24) nb -= 24;
                    double ce = cEng[i];
                    double bias = cAct[i] ? 0.25 : -0.125;
                    double s = sw[(cTag[i] + rnd) & 7];
                    npW[i] = Wrap16(pW[i] + ce - pZ[nb] + bias);
                    npX[i] = Wrap16(pX[i] + pW[nb] - pY[i] + s);
                    npY[i] = Wrap16(pY[i] + pX[nb] - pZ[i] - bias);
                    npZ[i] = Wrap16(pZ[i] + pY[nb] - pW[i] + ce);
                }

                (pW, npW) = (npW, pW);
                (pX, npX) = (npX, pX);
                (pY, npY) = (npY, pY);
                (pZ, npZ) = (npZ, pZ);

                pW[pivot] = Wrap16(pW[pivot] + 0.5);
                pX[pivot] = Wrap16(pX[pivot] - 0.25);
                pY[pivot] = Wrap16(pY[pivot] + 0.125);
                pZ[pivot] = Wrap16(pZ[pivot] - 0.375);
            }

            int acc = 0;
            for (int i = 0; i < 24; i++)
            {
                int e8 = (int)Math.Floor(cEng[i] * 8.0);
                int b = cAct[i] ? 1 : 0;
                int tag = cTag[i];
                acc = unchecked((acc * 31 + tag * 17 + e8 * 7 + b) ^ (tag * 131 + e8));
            }

            for (int i = 0; i < 24; i++)
            {
                int q = unchecked(
                    (int)Math.Floor(pW[i] * 8.0) * 3 +
                    (int)Math.Floor(pX[i] * 8.0) * 5 +
                    (int)Math.Floor(pY[i] * 8.0) * 7 +
                    (int)Math.Floor(pZ[i] * 8.0) * 11);
                acc = unchecked((acc * 37 + q) ^ (q * 19 + 1));
            }

            return acc;
        };
    }
}
