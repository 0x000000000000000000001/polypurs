package ffi.Test.AppSalesJoin1000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class AppSalesJoin1000FFICheatcodeFfi {
    private AppSalesJoin1000FFICheatcodeFfi() {}

    private static int hashI32(int k) {
        int x = k;
        x = ((x >>> 16) ^ x) * 0x45d9f3b;
        return (x >>> 16) ^ x;
    }

    private static boolean comesBefore(
        long profA, int regA, int catA,
        long profB, int regB, int catB
    ) {
        if (profA != profB) {
            return profA > profB;
        }
        if (regA != regB) {
            return regA < regB;
        }
        return catA < catB;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int prodN = 100;
        final int[] pId = new int[prodN];
        final int[] pCat = new int[prodN];
        final int[] pPrice = new int[prodN];
        final int[] pCost = new int[prodN];
        for (int i = 0; i < prodN; i++) {
            int c = 20 + (i * 19 + 5) % 180;
            pId[i] = i;
            pCat[i] = i % 10;
            pPrice[i] = c + 10 + (i * 13) % 90;
            pCost[i] = c;
        }

        final int saleN = Math.max(0, size);
        final int[] sProdId = new int[saleN];
        final int[] sRegion = new int[saleN];
        final int[] sQty = new int[saleN];
        for (int i = 0; i < saleN; i++) {
            sProdId[i] = (i * 37 + 11) % 120;
            sRegion[i] = (i * 7 + 3) % 8;
            sQty[i] = 1 + (i * 5) % 12;
        }

        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), saleN);

            int[] pHt = new int[256];
            Arrays.fill(pHt, -1);
            for (int i = 0; i < prodN; i++) {
                int s = hashI32(pId[i]) & 255;
                while (pHt[s] != -1) {
                    s = (s + 1) & 255;
                }
                pHt[s] = i;
            }

            boolean[] gUsed = new boolean[256];
            int[] gRegion = new int[256];
            int[] gCat = new int[256];
            long[] gRev = new long[256];
            long[] gProf = new long[256];
            long[] gUnits = new long[256];

            for (int i = 0; i < k; i++) {
                int spid = sProdId[i];
                int ps = hashI32(spid) & 255;
                int pi = -1;
                while (pHt[ps] != -1) {
                    int idx = pHt[ps];
                    if (pId[idx] == spid) {
                        pi = idx;
                        break;
                    }
                    ps = (ps + 1) & 255;
                }
                if (pi < 0) {
                    continue;
                }
                int reg = sRegion[i];
                int cat = pCat[pi];
                int gs = hashI32(reg * 1000 + cat) & 255;
                while (gUsed[gs] && (gRegion[gs] != reg || gCat[gs] != cat)) {
                    gs = (gs + 1) & 255;
                }
                if (!gUsed[gs]) {
                    gUsed[gs] = true;
                    gRegion[gs] = reg;
                    gCat[gs] = cat;
                    gRev[gs] = 0L;
                    gProf[gs] = 0L;
                    gUnits[gs] = 0L;
                }
                long q = sQty[i];
                gRev[gs] += q * (long) pPrice[pi];
                gProf[gs] += q * (long) (pPrice[pi] - pCost[pi]);
                gUnits[gs] += q;
            }

            int[] slots = new int[80];
            int sc = 0;
            for (int i = 0; i < 256; i++) {
                if (gUsed[i]) {
                    slots[sc++] = i;
                }
            }
            for (int i = 1; i < sc; i++) {
                int slot = slots[i];
                long prof = gProf[slot];
                int reg = gRegion[slot];
                int cat = gCat[slot];
                int j = i - 1;
                while (j >= 0) {
                    int sj = slots[j];
                    if (!comesBefore(prof, reg, cat, gProf[sj], gRegion[sj], gCat[sj])) {
                        break;
                    }
                    slots[j + 1] = sj;
                    j--;
                }
                slots[j + 1] = slot;
            }

            long acc = 0L;
            for (int i = 0; i < sc; i++) {
                int s = slots[i];
                acc = (acc * 31L + gRev[s] + gProf[s] * 3L + gUnits[s]) % 1_000_003L;
            }
            return (int) acc;
        };
    }
}
