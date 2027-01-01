package ffi.Test.OpticsProfunctor2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class OpticsProfunctor2000FFICheatcodeFfi {
    private OpticsProfunctor2000FFICheatcodeFfi() {}

    private static final int DISC_NONE = 0;
    private static final int DISC_FLAT = 2;
    private static final int DISC_PERCENT = 3;

    private static int psMod(long a, int b) {
        int r = (int) (a % b);
        return r < 0 ? r + b : r;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int initRegion = 7;
        final int initPriority = 3;
        final boolean initHasPrimary = true;
        final int initPrimaryBase = 50;
        final int initPrimaryDiscTag = DISC_FLAT;
        final int initPrimaryDiscVal = 10;

        final int[] initBase = new int[6];
        final int[] initTax = new int[6];
        final int[] initQty = new int[6];
        for (int j = 0; j < 6; j++) {
            int i = j + 1;
            initBase[j] = 50 + i * 17;
            initTax[j] = psMod((long) i * 7L + 3L, 41);
            initQty[j] = psMod(i, 5) + 1;
        }

        return arg -> {
            int n = ((Integer) arg).intValue();
            int region = initRegion;
            int priority = initPriority;
            boolean hasPrimary = initHasPrimary;
            int pBase = initPrimaryBase;
            int pDiscTag = initPrimaryDiscTag;
            int pDiscVal = initPrimaryDiscVal;

            int[] itemBase = new int[6];
            int[] itemTax = new int[6];
            int[] itemQty = new int[6];
            for (int j = 0; j < 6; j++) {
                itemBase[j] = initBase[j];
                itemTax[j] = initTax[j];
                itemQty[j] = initQty[j];
            }
            int[] tmpTax = new int[6];
            int acc = 0;

            for (int i = 0; i < n; i++) {
                priority = psMod((long) priority + (long) i * 3L + 1L, 1009);
                region = psMod((long) priority + i, 97);

                if (hasPrimary) {
                    pBase = psMod((long) pBase + region + 7L, 1_000_003);
                    if (pDiscTag == DISC_FLAT) {
                        pDiscVal = psMod((long) pDiscVal + 5L, 251);
                    }
                }

                int flatVal = (hasPrimary && pDiscTag == DISC_FLAT) ? pDiscVal : 0;

                for (int j = 0; j < 6; j++) {
                    itemBase[j] = psMod((long) itemBase[j] + flatVal + 1L, 1_000_003);
                }

                boolean ok = true;
                boolean checkFail = (i & 15) == 15;
                for (int j = 0; j < 6; j++) {
                    int t = itemTax[j];
                    if (checkFail && (t % 5 == 0)) {
                        ok = false;
                        break;
                    }
                    tmpTax[j] = psMod((long) t + 1L, 503);
                }
                if (ok) {
                    for (int j = 0; j < 6; j++) {
                        itemTax[j] = tmpTax[j];
                    }
                }

                int baseSum = 0;
                int qtySum = 0;
                for (int j = 0; j < 6; j++) {
                    baseSum += itemBase[j];
                    qtySum += itemQty[j];
                }
                int pb = hasPrimary ? pBase : 0;
                acc = psMod(
                    (long) acc + baseSum + (long) qtySum * 3L + pb + priority + flatVal,
                    1_000_003
                );
            }
            return acc;
        };
    }
}
