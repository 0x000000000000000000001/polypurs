package ffi.Test.ArrayRecordPipeline;

import java.util.function.Function;

// Imperative native Java implementation (primitive SoA arrays); only the seed is captured in makeAction.
public final class ArrayRecordPipelineFFICheatcodeFfi {
    private ArrayRecordPipelineFFICheatcodeFfi() {}

    private static final double[] STEP_WEIGHTS = {0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875, 1.0};
    private static final int[] TAG_OFFSETS = {3, 7, 11, 13, 17, 19, 23, 29};

    public static Function<Object, Object> makeAction(int seed) {
        return arg -> {
            int rounds = ((Integer) arg).intValue();
            double[] sw = STEP_WEIGHTS;
            int[] to = TAG_OFFSETS;

            boolean[] cAct = new boolean[24];
            double[] cEng = new double[24];
            int[] cTag = new int[24];
            double[] pW = new double[24];
            double[] pX = new double[24];
            double[] pY = new double[24];
            double[] pZ = new double[24];

            for (int i = 0; i < 24; i++) {
                cAct[i] = ((i + seed) & 1) == 0;
                double e = sw[(i * 5 + seed) & 7] + (((i + seed) & 2) == 0 ? 1.0 : -0.5);
                while (e >= 16.0) {
                    e -= 32.0;
                }
                while (e < -16.0) {
                    e += 32.0;
                }
                cEng[i] = e;
                cTag[i] = (i * 13 + seed * 7) & 255;

                double w0 = sw[(i + seed) & 7];
                double w1 = sw[(i * 3 + seed) & 7];
                double v = w0 + 0.5;
                if (v >= 16.0) {
                    v -= 32.0;
                }
                pW[i] = v;
                v = w1 - 0.75;
                if (v < -16.0) {
                    v += 32.0;
                }
                pX[i] = v;
                pY[i] = w0 - w1;
                pZ[i] = w0 + w1 - 0.25;
            }

            boolean[] nAct = new boolean[24];
            double[] nEng = new double[24];
            int[] nTag = new int[24];
            double[] npW = new double[24];
            double[] npX = new double[24];
            double[] npY = new double[24];
            double[] npZ = new double[24];

            for (int rnd = 0; rnd < rounds; rnd++) {
                for (int i = 0; i < 24; i++) {
                    int pi = i > 0 ? i - 1 : 23;
                    int ni = i < 23 ? i + 1 : 0;
                    double w = sw[(i + rnd) & 7];
                    int off = to[(i * 3 + rnd) & 7];
                    boolean actI = cAct[i];
                    double e = actI
                        ? (cEng[i] + w + cEng[pi] - cEng[ni])
                        : (cEng[i] + cEng[ni] - cEng[pi] - w);
                    while (e >= 16.0) {
                        e -= 32.0;
                    }
                    while (e < -16.0) {
                        e += 32.0;
                    }
                    int t = (cTag[i] ^ (cTag[pi] + cTag[ni] + off)) & 1023;
                    nEng[i] = e;
                    nTag[i] = t;
                    nAct[i] = ((t & 1) == 0) || (actI != cAct[ni]);
                }

                boolean[] tmpAct = cAct; cAct = nAct; nAct = tmpAct;
                double[] tmpEng = cEng; cEng = nEng; nEng = tmpEng;
                int[] tmpTag = cTag; cTag = nTag; nTag = tmpTag;

                int pivot = (rnd * 7) % 24;
                cAct[pivot] = !cAct[pivot];
                double pe = cEng[pivot] + 0.375;
                while (pe >= 16.0) {
                    pe -= 32.0;
                }
                while (pe < -16.0) {
                    pe += 32.0;
                }
                cEng[pivot] = pe;
                cTag[pivot] = cTag[pivot] ^ (rnd * 17);

                for (int i = 0; i < 24; i++) {
                    int nb = i + 5;
                    if (nb >= 24) {
                        nb -= 24;
                    }
                    double ce = cEng[i];
                    double bias = cAct[i] ? 0.25 : -0.125;
                    double s = sw[(cTag[i] + rnd) & 7];

                    double vw = pW[i] + ce - pZ[nb] + bias;
                    while (vw >= 16.0) {
                        vw -= 32.0;
                    }
                    while (vw < -16.0) {
                        vw += 32.0;
                    }
                    double vx = pX[i] + pW[nb] - pY[i] + s;
                    while (vx >= 16.0) {
                        vx -= 32.0;
                    }
                    while (vx < -16.0) {
                        vx += 32.0;
                    }
                    double vy = pY[i] + pX[nb] - pZ[i] - bias;
                    while (vy >= 16.0) {
                        vy -= 32.0;
                    }
                    while (vy < -16.0) {
                        vy += 32.0;
                    }
                    double vz = pZ[i] + pY[nb] - pW[i] + ce;
                    while (vz >= 16.0) {
                        vz -= 32.0;
                    }
                    while (vz < -16.0) {
                        vz += 32.0;
                    }
                    npW[i] = vw;
                    npX[i] = vx;
                    npY[i] = vy;
                    npZ[i] = vz;
                }

                double[] tw = pW; pW = npW; npW = tw;
                double[] tx = pX; pX = npX; npX = tx;
                double[] ty = pY; pY = npY; npY = ty;
                double[] tz = pZ; pZ = npZ; npZ = tz;

                double vw = pW[pivot] + 0.5;
                while (vw >= 16.0) {
                    vw -= 32.0;
                }
                pW[pivot] = vw;

                double vx = pX[pivot] - 0.25;
                while (vx < -16.0) {
                    vx += 32.0;
                }
                pX[pivot] = vx;

                double vy = pY[pivot] + 0.125;
                while (vy >= 16.0) {
                    vy -= 32.0;
                }
                pY[pivot] = vy;

                double vz = pZ[pivot] - 0.375;
                while (vz < -16.0) {
                    vz += 32.0;
                }
                pZ[pivot] = vz;
            }

            int acc = 0;
            for (int i = 0; i < 24; i++) {
                int e8 = (int) Math.floor(cEng[i] * 8.0);
                int b = cAct[i] ? 1 : 0;
                int tag = cTag[i];
                acc = (acc * 31 + tag * 17 + e8 * 7 + b) ^ (tag * 131 + e8);
            }
            for (int i = 0; i < 24; i++) {
                int q = (int) Math.floor(pW[i] * 8.0) * 3
                    + (int) Math.floor(pX[i] * 8.0) * 5
                    + (int) Math.floor(pY[i] * 8.0) * 7
                    + (int) Math.floor(pZ[i] * 8.0) * 11;
                acc = (acc * 37 + q) ^ (q * 19 + 1);
            }
            return acc;
        };
    }
}
