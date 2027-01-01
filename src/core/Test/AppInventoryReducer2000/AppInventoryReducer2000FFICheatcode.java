package ffi.Test.AppInventoryReducer2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class AppInventoryReducer2000FFICheatcodeFfi {
    private AppInventoryReducer2000FFICheatcodeFfi() {}

    private static final byte ACT_ADD = 0;
    private static final byte ACT_RESTOCK = 1;
    private static final byte ACT_SELL = 2;
    private static final byte ACT_RESERVE = 3;
    private static final byte ACT_RELEASE = 4;
    private static final byte ACT_REPRICE = 5;
    private static final byte ACT_MOVE = 6;
    private static final byte ACT_RENAME = 7;
    private static final byte ACT_DISC = 8;
    private static final byte ACT_AUDIT = 9;

    private static int hashI32(int k) {
        int x = k;
        x = ((x >>> 16) ^ x) * 0x45d9f3b;
        return (x >>> 16) ^ x;
    }

    private static int invFind(boolean[] used, int[] hSku, int sku) {
        int s = hashI32(sku) & 255;
        while (used[s] && hSku[s] != sku) {
            s = (s + 1) & 255;
        }
        return s;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final byte[] tag = new byte[n];
        final int[] a = new int[n];
        final int[] b = new int[n];
        final int[] c = new int[n];
        final int[] d = new int[n];
        final String[] names = new String[n];

        for (int i = 0; i < n; i++) {
            if (i < 64) {
                tag[i] = ACT_ADD;
                a[i] = i;
                b[i] = 100 + (i * 37) % 900;
                c[i] = i % 6;
                d[i] = i % 16;
                names[i] = "sku_" + i;
            } else {
                int sku = (i * 23 + 7) % 64;
                switch (i % 10) {
                    case 0 -> { tag[i] = ACT_RESTOCK; a[i] = sku; b[i] = 1 + (i % 12); }
                    case 1 -> { tag[i] = ACT_SELL; a[i] = sku; b[i] = 1 + (i % 7); }
                    case 2 -> { tag[i] = ACT_RESERVE; a[i] = sku; b[i] = 1 + (i % 5); }
                    case 3 -> { tag[i] = ACT_RELEASE; a[i] = sku; b[i] = 1 + (i % 4); }
                    case 4 -> { tag[i] = ACT_REPRICE; a[i] = sku; b[i] = 120 + (i * 19) % 800; }
                    case 5 -> { tag[i] = ACT_MOVE; a[i] = sku; b[i] = (i * 5) % 16; }
                    case 6 -> { tag[i] = ACT_RENAME; a[i] = sku; names[i] = "rn_" + (i % 31); }
                    case 7 -> { tag[i] = ACT_SELL; a[i] = sku; b[i] = 2; }
                    case 8 -> {
                        if (i % 40 == 8) {
                            tag[i] = ACT_DISC;
                            a[i] = i % 6;
                            b[i] = 5;
                        } else {
                            tag[i] = ACT_RESTOCK;
                            a[i] = sku;
                            b[i] = 3;
                        }
                    }
                    default -> { tag[i] = ACT_AUDIT; a[i] = i % 97; }
                }
            }
        }

        return arg -> {
            int countArg = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, countArg), n);
            boolean[] used = new boolean[256];
            int[] hSku = new int[256];
            int[] hQty = new int[256];
            int[] hRes = new int[256];
            int[] hPrice = new int[256];
            int[] hBin = new int[256];
            int[] hCat = new int[256];
            String[] hName = new String[256];

            int itemCount = 0;
            long rev = 0L;
            long aud = 0L;

            for (int i = 0; i < k; i++) {
                switch (tag[i]) {
                    case ACT_ADD -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (!used[slot]) {
                            itemCount++;
                        }
                        used[slot] = true;
                        hSku[slot] = a[i];
                        hQty[slot] = 10;
                        hRes[slot] = 0;
                        hPrice[slot] = b[i];
                        hCat[slot] = c[i];
                        hBin[slot] = d[i];
                        hName[slot] = names[i];
                    }
                    case ACT_RESTOCK -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (used[slot]) {
                            hQty[slot] += b[i];
                        }
                    }
                    case ACT_SELL -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (used[slot]) {
                            int avail = hQty[slot] - hRes[slot];
                            int sold = avail < b[i] ? avail : b[i];
                            if (sold > 0) {
                                hQty[slot] -= sold;
                                rev = (rev + (long) sold * (long) hPrice[slot]) % 1_000_003L;
                            }
                        }
                    }
                    case ACT_RESERVE -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (used[slot]) {
                            int avail = hQty[slot] - hRes[slot];
                            int take = avail < b[i] ? avail : b[i];
                            hRes[slot] += take;
                        }
                    }
                    case ACT_RELEASE -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (used[slot]) {
                            int rel = hRes[slot] < b[i] ? hRes[slot] : b[i];
                            hRes[slot] -= rel;
                        }
                    }
                    case ACT_REPRICE -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (used[slot]) {
                            hPrice[slot] = b[i];
                        }
                    }
                    case ACT_MOVE -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (used[slot]) {
                            hBin[slot] = b[i];
                        }
                    }
                    case ACT_RENAME -> {
                        int slot = invFind(used, hSku, a[i]);
                        if (used[slot]) {
                            hName[slot] = names[i];
                        }
                    }
                    case ACT_DISC -> {
                        int cat = a[i];
                        int factor = 100 - b[i];
                        for (int s = 0; s < 256; s++) {
                            if (used[s] && hCat[s] == cat) {
                                int np = (hPrice[s] * factor) / 100;
                                hPrice[s] = np > 10 ? np : 10;
                            }
                        }
                    }
                    default -> aud = (aud + a[i] + itemCount) % 1_000_003L;
                }
            }

            int[] slots = new int[itemCount];
            int sc = 0;
            for (int s = 0; s < 256; s++) {
                if (used[s]) {
                    slots[sc++] = s;
                }
            }
            for (int i = 1; i < sc; i++) {
                int slot = slots[i];
                int key = hSku[slot];
                int j = i - 1;
                while (j >= 0 && hSku[slots[j]] > key) {
                    slots[j + 1] = slots[j];
                    j--;
                }
                slots[j + 1] = slot;
            }
            long sh = 0L;
            for (int i = 0; i < sc; i++) {
                int s = slots[i];
                sh = (sh * 7L + (long) hQty[s] * 3L + hRes[s] + hPrice[s] + hBin[s]) % 1_000_003L;
            }
            return (int) ((rev + aud * 13L + sh) % 1_000_003L);
        };
    }
}
